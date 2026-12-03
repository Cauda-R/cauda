# Live end-to-end test of the OpenAI extraction call. Runs ONLY when the environment
# variable OPENAI_API_KEY is set (a few cents per run); otherwise skipped, so continuous
# integration and machines without a key are unaffected.

test_that("cauda.extract works end to end against the live API", {
  skip_on_cran()
  skip_if(nchar(Sys.getenv("OPENAI_API_KEY")) < 10, "OPENAI_API_KEY not set")
  txt <- paste(
    "In a cohort of 5,000 adults followed for ten years, regular smoking increased the",
    "risk of lung cancer (hazard ratio 8.2, 95% CI 6.1 to 11.0). The authors argue that",
    "tar deposition in the airway epithelium mediates much of this effect, and that",
    "higher cigarette taxes reduce smoking prevalence.")
  claims <- cauda.extract(txt, paper_id = "live_test", verbose = FALSE)
  expect_s3_class(claims, "data.frame")
  expect_gt(nrow(claims), 0L)
  expect_true(all(c("verbatim_quote", "source", "target", "claim_type", "quote_verified") %in% names(claims)))
  expect_true(any(grepl("smok", claims$source, ignore.case = TRUE) &
                  grepl("cancer", claims$target, ignore.case = TRUE)))
  expect_true(mean(claims$quote_verified, na.rm = TRUE) >= 0.8)   # quotations found in the source
  expect_true(!is.null(attr(claims, "raw_response")))
  dag <- cauda.claims_to_dag(claims, verbose = FALSE)
  expect_true(!is.null(dag))
})
