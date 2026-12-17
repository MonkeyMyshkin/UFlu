# Make web-sized WebP copies of the source illustrations for a scenario.
# Usage (repo root): Rscript tools/compress_images.R
# Needs the `cwebp` command-line tool (e.g. `brew install webp`).
map <- c(
  "Qwen-Logo.png"       = "logo.webp",
  "Qwen-Trace.png"      = "trace.webp",
  "Qwen-School.png"     = "school.webp",
  "Qwen-PositivePM.png" = "positive_pm.webp",
  "Qwen-SadPM.png"      = "sad_pm.webp",
  "Qwen-Doctor.png"     = "doctor.webp"
)
out_dir <- "scenarios/prototype/img"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
for (src in names(map)) {
  dest <- file.path(out_dir, map[[src]])
  status <- system2("cwebp", c("-quiet", "-q", "80", "-m", "6", "-resize", "800", "0",
                               shQuote(file.path("Assets", src)), "-o", shQuote(dest)))
  if (status != 0) stop("cwebp failed for ", src)
  cat(sprintf("%-22s -> %-18s %6.0f kB\n", src, map[[src]], file.size(dest) / 1024))
}
