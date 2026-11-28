# Controlled validation of CAUDA's graph/implication/testing components on
# synthetic DAGs whose correct answers are known BEFORE running the software.
#
# Part A: structure. For each graph the expected basis-set implications were
#   derived by hand from the local Markov property (each non-adjacent pair is
#   independent given the parents of the later variable in a topological
#   order) and are written below, independent of CAUDA/dagitty output.
# Part B: discrimination. Markov-equivalent graphs must share all
#   implications; chain vs collider must discriminate; a rival that lacks a
#   variable must be "not evaluable".
# Part C: statistics. Linear-Gaussian data are simulated from known graphs;
#   we record the rejection rate of a TRUE implication (should be near alpha)
#   and of a VIOLATED implication (power), and check that an unmapped variable
#   is reported as untestable.
#
# Run from the repository root:  source("validation/synthetic_dags/synthetic_validation.R")
# Results are written to validation/synthetic_dags/synthetic_validation_results.csv

suppressMessages({ if (!"cauda" %in% loadedNamespaces()) devtools::load_all(".", quiet = TRUE) })
source("tests/testthat/helper-claims.R")

norm_ci <- function(x, y, z) {
  z <- trimws(unlist(strsplit(as.character(z), "[,;]")))
  z <- sort(z[nzchar(z) & z != "(nothing)" & !is.na(z)])
  xy <- sort(c(x, y))
  paste0(xy[1], " _||_ ", xy[2], " | ", paste(z, collapse = ","))
}
build <- function(src, tgt) cauda.claims_to_dag(make_claims_df(source = src, target = tgt),
                                                 canonicalize_nodes = FALSE, verbose = FALSE)
got <- function(dag) {
  r <- cauda.dagitty(dag, verbose = FALSE)
  if (r$n_implications == 0) return(character(0))
  sort(mapply(norm_ci, r$implied_CIs$X, r$implied_CIs$Y, r$implied_CIs$Z))
}
E <- function(...) sort(c(...))

res <- list(); add <- function(part, name, expected, observed, pass) {
  res[[length(res) + 1]] <<- data.frame(part = part, check = name,
    expected = paste(expected, collapse = "; "), observed = paste(observed, collapse = "; "),
    pass = pass, stringsAsFactors = FALSE)
}

## ---- Part A: structure (hand-derived expectations) ----
A <- list(
  chain3   = list(s = c("X","Y"),         t = c("Y","Z"),         e = E("X _||_ Z | Y")),
  fork3    = list(s = c("A","A"),         t = c("B","C"),         e = E("B _||_ C | A")),
  collider = list(s = c("B","C"),         t = c("A","A"),         e = E("B _||_ C | ")),
  triangle = list(s = c("X","Y","X"),     t = c("Y","Z","Z"),     e = character(0)),
  disconn  = list(s = c("A"),             t = c("B"),             e = NULL), # C isolated: needs a 3rd node; handled below
  chain4   = list(s = c("W","X","Y"),     t = c("X","Y","Z"),     e = E("W _||_ Y | X","W _||_ Z | Y","X _||_ Z | Y"))
)
for (nm in setdiff(names(A), "disconn")) {
  o <- got(build(A[[nm]]$s, A[[nm]]$t))
  add("A_structure", nm, A[[nm]]$e, o, identical(unname(o), unname(A[[nm]]$e)))
}
# Mediator with confounder: Z->X, Z->Y, X->M, M->Y  (non-adjacent: Z-M, X-Y)
mc <- build(c("Z","Z","X","M"), c("X","Y","M","Y"))
o <- got(mc)
# non-adjacent pairs: X-Y? X->M->Y, X and Y not adjacent -> X _||_ Y | Z,M ; Z-M -> Z _||_ M | X
add("A_structure", "confounded_mediator", E("M _||_ Z | X","X _||_ Y | M,Z"), o,
    identical(unname(o), unname(E("M _||_ Z | X","X _||_ Y | M,Z"))))

## ---- Part B: discrimination ----
chain <- build(c("X","Y"), c("Y","Z"))
fork  <- build(c("Y","Y"), c("X","Z"))          # X<-Y->Z, Markov-equivalent to chain
rchn  <- build(c("Z","Y"), c("Y","X"))          # Z->Y->X, Markov-equivalent
coll  <- build(c("X","Z"), c("Y","Y"))          # X->Y<-Z
cmp_eq <- cauda.dagitty_compare(list(chain = chain, fork = fork, rchain = rchn), verbose = FALSE)
add("B_discrimination", "markov_equivalent_not_discriminating", "0 discriminating",
    paste(nrow(cmp_eq$discriminating), "discriminating"), nrow(cmp_eq$discriminating) == 0)
cmp_cc <- cauda.dagitty_compare(list(chain = chain, collider = coll), verbose = FALSE)
add("B_discrimination", "chain_vs_collider_discriminates", "both theories' implications discriminating",
    paste(sort(unique(cmp_cc$discriminating$theory)), collapse = ","),
    setequal(unique(cmp_cc$discriminating$theory), c("chain","collider")))
big <- build(c("X","Y","Y"), c("Y","Z","W"))   # has extra variable W
cmp_ne <- cauda.dagitty_compare(list(chain = chain, big = big), verbose = FALSE)
ai <- cmp_ne$all_implications
ne <- any(grepl("big", ai$not_evaluable_in[ai$theory == "chain"]) | FALSE) ||
      any(ai$theory == "big" & grepl("chain", ai$not_evaluable_in))
add("B_discrimination", "missing_variable_reported_not_evaluable", "reported not evaluable, not discriminating",
    paste("not_evaluable reported:", ne), isTRUE(ne))

## ---- Part C: statistics on simulated data ----
set.seed(2026)
reps <- 500; n <- 200; alpha <- 0.05
dag_chain <- chain
vm <- c(X = "x", Y = "y", Z = "z")
pv <- function(data) cauda.test_implications(dag_chain, data, vm, verbose = FALSE)$tested$p_value[1]
p_true <- p_viol <- numeric(reps)
for (i in seq_len(reps)) {
  x <- rnorm(n); y <- 0.7 * x + rnorm(n)
  z <- 0.7 * y + rnorm(n)                    # truth: X _||_ Z | Y holds
  p_true[i] <- pv(data.frame(x = x, y = y, z = z))
  z2 <- 0.7 * y + 0.3 * x + rnorm(n)         # direct X->Z: implication violated
  p_viol[i] <- pv(data.frame(x = x, y = y, z = z2))
}
t1 <- mean(p_true < alpha); pw <- mean(p_viol < alpha)
add("C_statistics", "type_I_rate_true_implication(alpha=0.05, n=200, 500 reps)", "approx 0.05 (0.03-0.07)",
    sprintf("%.3f", t1), t1 >= 0.03 && t1 <= 0.07)
add("C_statistics", "power_violated_implication(direct effect 0.3, n=200, 500 reps)", ">= 0.80",
    sprintf("%.3f", pw), pw >= 0.80)
um <- cauda.test_implications(dag_chain, data.frame(x = rnorm(50), y = rnorm(50)),
                              c(X = "x", Y = "y"), verbose = FALSE)
add("C_statistics", "unmapped_variable_reported_untestable", "n_tested 0, n_untestable 1",
    sprintf("n_tested %d, n_untestable %d", um$n_tested, um$n_untestable),
    um$n_tested == 0 && um$n_untestable == 1)

out <- do.call(rbind, res)
write.csv(out, "validation/synthetic_dags/synthetic_validation_results.csv", row.names = FALSE)
print(out[, c("part","check","observed","pass")], row.names = FALSE)
cat(sprintf("\n%d of %d checks passed\n", sum(out$pass), nrow(out)))
