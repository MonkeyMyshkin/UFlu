# SPDX-License-Identifier: GPL-3.0-or-later
# Build the Shinylive student app into site/.
#
# Usage (repo root):
#   UFLU_RELAY_URL=https://uflu-relay.<sub>.workers.dev Rscript tools/build_client.R
#
# uflusim must be installed from r-universe, so that shinylive bundles its
# WebAssembly build, and must be the version in uflusim/DESCRIPTION:
#   install.packages("uflusim", repos = c("https://monkeymyshkin.r-universe.dev", "https://cloud.r-project.org"))
# Environment:
#   UFLU_RELAY_URL       relay Worker address (required)
#   UFLU_SCENARIOS       scenarios folder to ship (default "scenarios")
#   UFLU_ALLOW_MISMATCH  "true" to build with a different installed uflusim (local testing only)
relay <- sub("/$", "", Sys.getenv("UFLU_RELAY_URL"))
if (!nzchar(relay)) stop("Set UFLU_RELAY_URL")
scen_root <- Sys.getenv("UFLU_SCENARIOS", "scenarios")

# ---- the installed uflusim must be the WebAssembly build of this version
want <- read.dcf("uflusim/DESCRIPTION", fields = "Version")[[1]]
have <- as.character(utils::packageVersion("uflusim"))
repo <- utils::packageDescription("uflusim")$Repository
if (is.null(repo) || !grepl("r-universe\\.dev$", repo)) {
  stop("uflusim is not installed from r-universe, so shinylive can't bundle its WebAssembly build.")
}
if (have != want) {
  msg <- sprintf("Installed uflusim is %s but uflusim/DESCRIPTION is %s (has r-universe built it yet?)", have, want)
  if (identical(Sys.getenv("UFLU_ALLOW_MISMATCH"), "true")) warning(msg) else stop(msg)
}

sha <- tryCatch(system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE), error = function(e) "unknown")
client_version <- sprintf("%s+%s", want, Sys.getenv("GITHUB_SHA", sha) |> substr(1, 7))

# ---- assemble the app in a temporary folder
src <- file.path(tempdir(), "uflu-client")
unlink(src, recursive = TRUE); dir.create(src)
for (f in c("app.R", "R", "www")) invisible(file.copy(file.path("client", f), src, recursive = TRUE))
invisible(file.copy("shared/nicknames.json", file.path(src, "www")))

# Public scenario files only: scenario.yaml and its images, never exemplars
dir.create(file.path(src, "www", "scenarios"))
for (d in list.dirs(scen_root, recursive = FALSE)) {
  if (!file.exists(file.path(d, "scenario.yaml"))) next
  sc <- uflusim::read_scenario(d)            # stops on an invalid scenario
  out <- file.path(src, "www", "scenarios", basename(d))
  dir.create(out)
  file.copy(file.path(d, "scenario.yaml"), out)
  if (dir.exists(file.path(d, "img"))) file.copy(file.path(d, "img"), out, recursive = TRUE)
  message(sprintf("scenario %s v%s %s", sc$id, sc$version, substr(sc$hash, 1, 19)))
}
stopifnot(!length(list.files(src, pattern = "exemplars", recursive = TRUE)))

app <- readLines(file.path(src, "app.R"))
app <- sub('^RELAY_URL <- .*$', sprintf('RELAY_URL <- "%s"', relay), app)
app <- sub('^CLIENT_VERSION <- .*$', sprintf('CLIENT_VERSION <- "%s"', client_version), app)
writeLines(app, file.path(src, "app.R"))

# ---- export
unlink("site", recursive = TRUE)
shinylive::export(src, "site", quiet = TRUE)

# ---- add the loading/join screen to index.html
dir.create("site/loader")
for (f in c("loader.css", "loader.js")) file.copy(file.path("client/loader", f), "site/loader")
js <- readLines("site/loader/loader.js")
writeLines(sub("__UFLU_RELAY_URL__", relay, js, fixed = TRUE), "site/loader/loader.js")
logo <- list.files(file.path(src, "www", "scenarios"), pattern = "^logo[.]", recursive = TRUE, full.names = TRUE)[1]
invisible(file.copy(logo, "site/loader/logo.webp"))
invisible(file.copy("client/www/favicon.png", "site/favicon.png"))

idx <- paste(readLines("site/index.html"), collapse = "\n")
overlay <- paste(readLines("client/loader/loader.html"), collapse = "\n")
head_add <- paste0('<link rel="stylesheet" href="loader/loader.css">\n',
                   '<link rel="icon" href="favicon.png">\n',
                   '<meta name="description" content="UFlu: an outbreak-control teaching game">\n')
idx <- sub("<title>[^<]*</title>", "<title>UFlu</title>", idx)
idx <- sub("</head>", paste0(head_add, "</head>"), idx, fixed = TRUE)
idx <- sub("(<body[^>]*>)", paste0("\\1\n", gsub("\\\\", "\\\\\\\\", overlay), '\n<script src="loader/loader.js"></script>'), idx)
stopifnot(grepl("uflu-loader", idx), grepl("loader/loader.js", idx))
writeLines(idx, "site/index.html")

# Shinylive doesn't set a viewport tag on every version: make sure there is one
if (!grepl('name="viewport"', idx)) {
  writeLines(sub("<head>", '<head>\n<meta name="viewport" content="width=device-width, initial-scale=1">', idx, fixed = TRUE),
             "site/index.html")
}
message(sprintf("Built site/ (client %s, relay %s)", client_version, relay))
