# CAUDA

**What is CAUDA?** An R package with two independent capabilities: (1) extracting causal claims from academic papers, assembling them into source-traceable directed acyclic graphs (DAGs), and testing those graphs' implications against real data, and (2) learning a causal DAG directly from tabular data using structure-learning algorithms.

**Status:** In active development. See [Known Issues](#known-issues) below — some functions in this repository are not currently working.
**License:** MIT

**Validation:** `validation/synthetic_dags/synthetic_validation.R` checks the graph, discrimination, and testing components against synthetic graphs whose correct answers were written by hand first (12 of 12 checks pass; results in `synthetic_validation_results.csv`).

---

## 1. Literature → DAG → Empirical Test pipeline

This is CAUDA's primary, actively maintained capability, and the one used to produce every result in the accompanying paper. Given one or more papers, it extracts causal claims with a source quotation, builds a DAG with per-edge provenance, critiques each claim's evidentiary strength, derives the DAG's testable conditional-independence implications via `dagitty`, and tests those implications against a real dataset you supply.

```r
library(cauda)
Sys.setenv(OPENAI_API_KEY = "sk-your-api-key")

# 1. Extract claims from one or more PDFs (or raw text)
claims <- cauda.extract_pdf("paper.pdf", paper_id = "paper1")
# claims_multi <- cauda.extract_multi(list("paper1.pdf", "paper2.pdf"), is_pdf = TRUE)

# 2. Build a DAG from the extracted claims (source traceability preserved per edge)
dag <- cauda.claims_to_dag(claims)

# 3. Critique each claim's evidentiary support (confounding, reverse causation, selection)
claims_critiqued <- cauda.critique(claims)

# 4. Derive the DAG's testable implications
implications <- cauda.dagitty(dag)
implications$implied_CIs      # data frame of implied conditional independencies
cat(implications$dagitty_string)  # paste into https://dagitty.net for interactive editing

# 5. Comparing multiple theories? Derive implications for each DAG and see which
#    implications a rival DAG does not entail (checked by d-separation, not by
#    comparing implication lists)
comparison <- cauda.dagitty_compare(list(theoryA = dagA, theoryB = dagB))

# 6. Test implications against a real dataset you provide
var_map <- c("OxyContin distribution" = "arcos_total_pills",
             "overdose deaths"        = "overdose_deaths_total")
test_result <- cauda.test_implications(dag, my_data, var_map)
# test_result$untestable has a `reason` column naming exactly which
# variable had no mapped data column, for every implication that couldn't be tested
```

`cauda.synthesize()` and `cauda.validate_dag()` are also part of this pipeline: `cauda.synthesize(text, claims, critique)` produces a narrative synthesis of a paper's claims and their critique, and `cauda.validate_dag(extracted_dag, ground_truth_dag)` scores an extracted DAG against a hand-built reference DAG (used for the validation reported in the paper).

All of this is also available through the accompanying Shiny app, which adds interactive DAG editing and a guided real-data-mapping UI: **[live demo](https://aadisoni.shinyapps.io/cauda-paper-analysis/)** (tabs: Status & Summary, Detailed Claims, Critique, Synthesis, Causal DAG, Testable Implications, Compare Theories, Test Against Real Data).

For the full method description, worked examples on real papers, and an honest accounting of what this pipeline does and does not currently do well, see the accompanying paper. `validation/reference_claims.md` and the extraction/test output files in `validation/output/` are the real inputs and outputs behind that paper's results, produced by the scripts in `validation/`.

---

## 2. Tabular causal discovery

A separate, independent feature for learning a causal structure directly from a data frame, using `bnlearn` structure-learning algorithms plus correlation and partial-correlation analysis. This does not use claim extraction or an LLM.

```r
library(cauda)

data <- data.frame(
  Age      = c(25, 30, 45, 50),
  Exercise = c(3, 5, 2, 1),
  Health   = c(7, 8, 5, 4)
)

# Interactive, all-in-one walkthrough (pauses between steps with readline() —
# run this in an interactive R session, not a script or Shiny server)
results <- cauda.analyze(data, target = "Health")

# Or call the individual steps directly, which is what you want for scripted use:
dag   <- cauda.dag(data)          # learn the causal network
corr  <- cauda.corr(data)         # Pearson / Spearman / Kendall correlations
pcorr <- cauda.pcorr(data)        # partial correlations (direct effects)
opt   <- cauda.optimize(data)     # recommended variable values
cons  <- cauda.consensus(data)    # structure learned across several bnlearn algorithms
```

---

## Installation

```r
# the archived release described in the SoftwareX paper:
remotes::install_github("Cauda-R/cauda@v0.1.0")

# or the latest development version:
remotes::install_github("Cauda-R/cauda")
```

If a dependency fails to install:

```r
install.packages(c("bnlearn", "ppcor", "iml", "tidyverse", "dagitty", "igraph", "qgraph", "corrplot"))
remotes::install_github("Cauda-R/cauda", force = TRUE)
```

### OpenAI setup (required for the extraction/critique/synthesis pipeline only)

1. Create a key at <https://platform.openai.com/api/keys>.
2. `Sys.setenv(OPENAI_API_KEY = "sk-your-actual-key")`, or add it to a `.Renviron` file, which `cauda.extract()`, `cauda.critique()`, and `cauda.synthesize()` read automatically. All other functions run offline (node merging in `cauda.claims_to_dag()` uses the model when a key is set and an offline edit-distance fallback otherwise).
3. Add a payment method at <https://platform.openai.com/account/billing> and set a usage limit.

The tabular causal-discovery functions in Section 2 above do not call OpenAI and don't need a key.

---

## Known issues

- **`cauda.analyze()`** calls `readline()` between steps and so requires an interactive R session; it will hang or error under `Rscript`, in a Shiny server process, or in any other non-interactive context. Call `cauda.dag()`, `cauda.corr()`, `cauda.pcorr()`, and `cauda.optimize()` directly instead for scripted or automated use.
- Claim extraction (`cauda.extract()` / `cauda.extract_pdf()` / `cauda.extract_multi()`) asks the language model to quote source text verbatim, then checks each quotation against the source text with `cauda.verify_quotes()` (on by default, approximate matching with a 15% edit-distance tolerance) and adds `quote_verified` / `quote_verification` columns. This establishes that the quoted text appears in the source, not that the extracted edge states what the passage means; claim-to-edge accuracy is a separate question, and the paper reports that exact endpoint recovery was weak (1 of 14 reference relationships matched on both endpoints). Treat every edge as something to review against the source.

A previous version of this package also exported `cauda.analyze_papers()`, `cauda.batch_process()`, `cauda.papers_summary()`, `cauda.papers_metrics()`, `cauda.papers_anomalies()`, and `cauda.papers_quality_gates()` (in `R/01-paper-core.R` and `R/02-paper.R`). These were never a working implementation — `cauda.batch_process()` was a stub that returned an empty result regardless of input, and the metrics it fed into were hardcoded rather than computed — and calling any of them referenced two other functions, `extract_claims_batch()` and `evaluate_single_paper_v2()`, that did not exist anywhere in the package. Nothing else in the package (including the Shiny app) depended on them, so they have been removed rather than fixed in place; use the pipeline in Section 1 above instead, which is what actually produced every result in the paper.

The `testthat` suite in `tests/testthat/` covers quote verification, node-label canonicalization, JSON parsing, claim-to-DAG construction, `cauda.dagitty()` (including the cross-graph comparison by d-separation and its not-evaluable handling), `cauda.test_implications()`, the tabular functions (`cauda.missing()`, `cauda.recode()`, `cauda.clean()`, `cauda.corr()`, `cauda.pcorr()`, `cauda.dag()`, `cauda.independence()`), and a smoke test that the Shiny app builds and its server starts. A live end-to-end test of `cauda.extract()` against the OpenAI API runs whenever `OPENAI_API_KEY` is set (it passes) and is skipped otherwise: 47 test blocks, 144 assertions with the key, 138 without. The package installs from the v0.1.0 tag and passes the 138 key-free assertions on Linux, Windows, and macOS (GitHub Actions workflow `install-and-test`). Run it with `devtools::test()`. An older `tests/test-extraction.R`, which asserted a stale `claim_type` schema, was removed earlier.

---

## Package organization

```
R/
├── 00-load-all.R              Package initialization
├── 02-claims-extraction.R     Claim extraction (cauda.extract / extract_pdf / extract_multi)
├── 03-critique-module.R       Evidentiary critique of each claim
├── 04-synthesis-module.R      Narrative synthesis of claims + critique
├── 05-dagitty-module.R        DAG → dagitty conversion, testable-implication derivation
├── 06-cauda-empirical-test.R  Testing implications against real data
├── 10-cauda.R                 DAG construction from claims + tabular causal discovery
└── zzz.R                      Package load message

inst/shiny/         Accompanying Shiny app (deployed at the live demo link above)
inst/extdata/       Real public dataset (CDC/DEA) used to test the opioid application's DAGs
validation/         Scripts that ran the real pipeline on the paper's 8 source papers
validation/output/  Their real, unedited output — the actual inputs behind the paper's results
data-raw/           Provenance script + raw cache for the data in inst/extdata/
man/                Function documentation (tabular-toolkit functions; extraction-pipeline
                    functions are documented via roxygen comments in R/ pending a doc rebuild)
vignettes/          Getting-started walkthrough for the tabular causal-discovery toolkit
```

---

## Help

- `?cauda.extract`, `?cauda.claims_to_dag`, `?cauda.dagitty`, `?cauda.test_implications` — in-R documentation for the extraction/DAG/testing pipeline
- **GitHub Issues:** <https://github.com/Cauda-R/cauda/issues>
