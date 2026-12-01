# From the repository root, run source("tests/check_analysis.R") in RStudio
# or Rscript tests/check_analysis.R [directory containing the original CSVs].
source("functions.R")
source("analysis.R")
stopifnot(requireNamespace("nortest", quietly = TRUE))

# The supplied rules use strict >, not >=. Missing production days are skipped.
stopifnot(identical(flag_points(c(70, 71, 80, 72, 140, 0, 141)),
                    c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE)))
stopifnot(identical(flag_points(c(70, 140, 0)), c(FALSE, FALSE, FALSE)))
stopifnot(identical(flag_points(c(81, 82, 0), run_length = 2), c(TRUE, TRUE, FALSE)))

fixture <- tempfile(fileext = ".csv")
writeLines(c("date,Product X", "2026-01-05,85", "2026-01-01,75",
             "2026-01-02,", "2026-01-03,80", "2026-01-06,0"), fixture)
d <- read_residue_file(fixture)
x <- flag_results(product_results(d, "Product X"), 70, 3, 140)
stopifnot(identical(x$row, c(2L, 4L, 1L, 5L)),
          identical(x$flagged, c(TRUE, TRUE, TRUE, FALSE)))
# Date filtering does not discard the start of a run before the window.
period <- report_results(x, as.Date("2026-01-03"), as.Date("2026-01-06"))
stopifnot(identical(period$flagged, c(TRUE, TRUE, FALSE)))
reviewed <- mark_exclusions(period, removed_rows = 4L, kept_rows = 1L)
stopifnot(identical(positive_results(reviewed), 85),
          sum(reviewed$residue[!reviewed$excluded] == 0) == 1,
          identical(reviewed$decision, c("Excluded", "Explicitly kept", "Included")))
restored <- mark_exclusions(period)
stopifnot(identical(positive_results(restored), c(80, 85)))
empty <- report_results(x, as.Date("2026-02-01"), as.Date("2026-02-02"))
stopifnot(nrow(empty) == 0, length(positive_results(mark_exclusions(empty))) == 0)
stopifnot(is.na(ad_result(1:7)$p), is.na(ad_result(rep(10, 8))$p),
          isTRUE(all.equal(ad_result(1:10)$p, ad_pvalue(1:10))))

# Entirely missing product and entirely zero product.
writeLines(c("date,A,B", "2026-01-01,,0", "2026-01-02,,0"), fixture)
d <- read_residue_file(fixture)
stopifnot(nrow(flag_results(product_results(d, "A"), 70, 3, 140)) == 0,
          length(positive_results(mark_exclusions(flag_results(product_results(d, "B"), 70, 3, 140)))) == 0)
# Malformed uploads fail with a useful message.
for (bad in list(c("date,A", "bad,2"), c("date,A", "2026-01-01,-1"),
                 c("date,A", "2026-01-01,1.5"), c("date,A", "2026-01-01,text"),
                 c("date,A,A", "2026-01-01,1,2"), c("date,A"))) {
  writeLines(bad, fixture)
  stopifnot(inherits(tryCatch(read_residue_file(fixture), error = identity), "error"))
}
unlink(fixture)

# Optional: compare all seven real products with independently calculated counts.
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  sample_dir <- args[1]
  expected <- data.frame(site = c(rep("A", 3), rep("B", 4)),
                         product = c("TT101", "TT204", "TT317", "TT402", "TT415", "TT433", "TT458"),
                         total = c(119, 76, 51, 39, 22, 18, 14),
                         zero = c(21, 22, 5, 6, 4, 2, 4),
                         flagged = c(9, 1, 0, 5, 1, 0, 3))
  for (i in seq_len(nrow(expected))) {
    e <- expected[i, ]
    d <- read_residue_file(file.path(sample_dir, paste0("thintin_site_", e$site, ".csv")))
    x <- flag_results(product_results(d, e$product), 70, 3, 140)
    stopifnot(nrow(x) == e$total, sum(x$residue == 0) == e$zero, sum(x$flagged) == e$flagged)
  }
}
cat("All executed analysis checks passed. Browser testing is still required.\n")
