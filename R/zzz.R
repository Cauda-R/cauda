# Package initialization - load everything
.onLoad <- function(libname, pkgname) {
  # Get package directory
  pkg_dir <- system.file(package = pkgname)

  # Just print ready message
  cat("\n╔════════════════════════════════════════════════════════════════╗\n")
  ver <- tryCatch(as.character(utils::packageVersion(pkgname)), error = function(e) "")
  txt <- paste0("CAUDA v", ver, " - Ready!")
  left <- (64 - nchar(txt)) %/% 2
  line <- paste0(strrep(" ", left), txt, strrep(" ", 64 - nchar(txt) - left))
  cat("║", line, "║\n", sep = "")
  cat("╚════════════════════════════════════════════════════════════════╝\n\n")
  cat("✅ All functions loaded:\n")
  cat("   • cauda.extract()       - Extract causal claims (hybrid Module 0 + Cauda)\n")
  cat("   • cauda.extract_multi() - Extract from multiple papers with source tracking\n")
  cat("   • cauda.extract_pdf()   - Convenience wrapper for single PDF\n")
  cat("   • cauda.critique()      - Evaluate claim strength & evidence gaps\n")
  cat("   • cauda.synthesize()    - Generate synthesis report\n")
  cat("   • cauda.claims_to_dag() - Build causal DAG from claims\n")
  cat("   • cauda.dag_theory()    - Plot pathway-colored DAG\n")
  cat("   • cauda.dagitty()       - Derive testable implications (conditional independencies)\n")
  cat("   • cauda.dagitty_compare() - Compare implications across competing-theory DAGs\n")
  cat("   • cauda.analyze()       - Data analysis (numeric datasets)\n\n")
}
