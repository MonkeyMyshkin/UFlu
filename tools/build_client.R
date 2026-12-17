# Build the Shinylive student app into site/.
# Usage (repo root):  UFLU_RELAY_URL=https://uflu-relay.<sub>.workers.dev Rscript tools/build_client.R
# uflusim must be installed from r-universe so shinylive bundles its WebAssembly build:
#   install.packages("uflusim", repos = c("https://monkeymyshkin.r-universe.dev", "https://cloud.r-project.org"))
relay <- Sys.getenv("UFLU_RELAY_URL")
if (!nzchar(relay)) stop("Set UFLU_RELAY_URL")
repo <- utils::packageDescription("uflusim")$Repository
if (is.null(repo) || !grepl("r-universe\\.dev$", repo)) {
  warning("uflusim is not installed from r-universe; shinylive cannot bundle its WebAssembly binary.")
}
src <- file.path(tempdir(), "uflu-client")
unlink(src, recursive = TRUE); dir.create(src)
file.copy(list.files("client", full.names = TRUE), src, recursive = TRUE)
app <- readLines(file.path(src, "app.R"))
app <- sub('^RELAY_URL <- .*$', sprintf('RELAY_URL <- "%s"', sub("/$", "", relay)), app)
writeLines(app, file.path(src, "app.R"))
unlink("site", recursive = TRUE)
shinylive::export(src, "site")
