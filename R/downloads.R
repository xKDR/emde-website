# ---------------------------------------------------------------------------
# downloads.R : build the downloadable packages from the database at render
# time. The front page gets all countries; a country page gets that country
# only. The code package is self-contained: it includes the inputs, the
# reproduction script and the expected outputs.
# ---------------------------------------------------------------------------

project_root <- function() dirname(dirname(err_db_path()))

zip_dir <- function(dir, out) {
  out <- normalizePath(out, mustWork = FALSE)
  unlink(out)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  utils::zip(zipfile = out, files = ".", flags = "-q -r")
  invisible(out)
}

write_json_file <- function(x, path) {
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA), path)
}

country_data_end <- function(tables, build) {
  if (nrow(tables$status) && !is.na(tables$status$last_obs[1])) {
    as.character(tables$status$last_obs[1])
  } else {
    as.character(build$data_end[1])
  }
}

country_config <- function(iso3, ccy) {
  cfg <- yaml::read_yaml(file.path(project_root(), "config.yml"))
  idx <- which(vapply(cfg$countries, function(e) {
    identical(toupper(as.character(e$ccy)), toupper(ccy))
  }, logical(1)))
  entry <- cfg$countries[[idx[1]]]
  overrides <- entry[setdiff(names(entry), c("code", "iso3", "ccy", "name", "region"))]
  list(config = cfg, entry = entry, settings = utils::modifyList(cfg$defaults, overrides))
}

country_tables <- function(con, build, iso3) {
  ctry <- country_row(con, iso3)
  ccy <- ctry$ccy[1]
  list(
    country = ctry,
    regimes = q(con, "SELECT * FROM regimes WHERE build_id = ? AND ccy = ? ORDER BY regime_no", build$build_id, ccy),
    online = q(con, "SELECT * FROM online WHERE ccy = ? AND engine_version = ? ORDER BY date", ccy, build$engine_version),
    returns = q(con, "SELECT date, series, ret FROM returns WHERE ccy = ? ORDER BY date, series", ccy),
    rates = q(con, "SELECT date, rate FROM rates WHERE ccy = ? ORDER BY date", ccy),
    status = q(con, "SELECT * FROM status WHERE build_id = ? AND ccy = ?", build$build_id, ccy),
    alerts = q(con, "SELECT * FROM alerts WHERE ccy = ? ORDER BY date", ccy),
    revisions = q(con, "SELECT r.*, substr(b.built_at, 1, 10) AS build_date FROM revisions r JOIN builds b ON b.build_id = r.build_id WHERE r.ccy = ? ORDER BY r.build_id DESC", ccy)
  )
}

write_country_tables <- function(tables, dir, build) {
  prefix <- paste0(tables$country$iso3[1], "_")
  write.csv(tables$country, file.path(dir, paste0(prefix, "country.csv")), row.names = FALSE, na = "")
  write.csv(tables$regimes, file.path(dir, paste0(prefix, "regimes.csv")), row.names = FALSE, na = "")
  write.csv(tables$online, file.path(dir, paste0(prefix, "online.csv")), row.names = FALSE, na = "")
  write.csv(tables$returns, file.path(dir, paste0(prefix, "returns.csv")), row.names = FALSE, na = "")
  write.csv(tables$rates, file.path(dir, paste0(prefix, "rates.csv")), row.names = FALSE, na = "")
  write.csv(tables$status, file.path(dir, paste0(prefix, "status.csv")), row.names = FALSE, na = "")
  write.csv(tables$alerts, file.path(dir, paste0(prefix, "alerts.csv")), row.names = FALSE, na = "")
  write.csv(tables$revisions, file.path(dir, paste0(prefix, "revisions.csv")), row.names = FALSE, na = "")
  invisible(prefix)
}

country_manifest <- function(tables, build, files) {
  ctry <- tables$country
  list(
    site = "Exchange rate regimes",
    scope = "country",
    iso3 = ctry$iso3[1], ccy = ctry$ccy[1], name = ctry$name[1],
    build_id = as.integer(build$build_id[1]), built_at = build$built_at[1], data_end = country_data_end(tables, build),
    config_hash = build$config_hash[1], code_hash = build$code_hash[1], engine_version = build$engine_version[1],
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    files = files
  )
}

country_readme <- function(tables, build, code = FALSE) {
  ctry <- tables$country
  what <- if (code) "code and data" else "data"
  paste0(
    "# ", ctry$name[1], " (", ctry$iso3[1], ") — exchange rate regime ", what, "\n\n",
    "Currency: ", ctry$ccy[1], "\n",
    "Data through: ", country_data_end(tables, build), "\n",
    "Build: ", build$build_id[1], " (", substr(build$built_at[1], 1, 10), ")\n",
    "Engine: ", build$engine_version[1], "\n\n",
    "The data come from the Bank for International Settlements (BIS) daily exchange rates\n",
    "(WS_XRU), converted to weekly Friday returns against the New Zealand dollar. The\n",
    "dated regimes use the Bai–Perron structural-break regression; the weekly online\n",
    "output comes from the Bayesian change-point filter and the variance detector.\n\n",
    if (code) paste0(
      "## Reproduce the dated regimes and filter output\n\n",
      "Requires Julia 1.12. From this directory:\n\n",
      "```sh\n",
      "julia --project=. reproduce.jl\n",
      "```\n\n",
      "The script reads `data/", ctry$iso3[1], "_returns.csv` and `settings.json`, writes\n",
      "`output/", ctry$iso3[1], "_regimes.csv` and `output/", ctry$iso3[1], "_online.csv`,\n",
      "and compares them with the files in `expected/`.\n\n"
    ) else "",
    "## Files\n\n",
    if (code) "" else paste0(
      "- `", ctry$iso3[1], "_regimes.csv` — dated regimes, coefficients and residual standard error\n",
      "- `", ctry$iso3[1], "_online.csv` — weekly filter output and variance statistics\n",
      "- `", ctry$iso3[1], "_returns.csv` — weekly returns used by both procedures\n",
      "- `", ctry$iso3[1], "_rates.csv` — daily exchange rate level\n",
      "- `", ctry$iso3[1], "_status.csv` — current status and headline figures\n",
      "- `", ctry$iso3[1], "_alerts.csv` — alert history\n",
      "- `", ctry$iso3[1], "_revisions.csv` — retrospective revisions\n",
      "- `", ctry$iso3[1], "_country.csv` — country metadata\n\n"
    ),
    "`manifest.json` records the build identifiers and hashes.\n"
  )
}

make_country_downloads <- function(con, build, iso3) {
  outdir <- getwd()
  tables <- country_tables(con, build, iso3)

  # data package
  data_dir <- tempfile("err_data_"); dir.create(data_dir)
  on.exit(unlink(data_dir, recursive = TRUE), add = TRUE)
  write_country_tables(tables, data_dir, build)
  data_files <- sort(list.files(data_dir))
  write_json_file(country_manifest(tables, build, c(data_files, "manifest.json", "README.md")), file.path(data_dir, "manifest.json"))
  writeLines(country_readme(tables, build, code = FALSE), file.path(data_dir, "README.md"))
  zip_dir(data_dir, file.path(outdir, paste0(iso3, "_data.zip")))

  # code package: source, inputs, expected outputs
  code_dir <- tempfile("err_code_"); dir.create(code_dir)
  on.exit(unlink(code_dir, recursive = TRUE), add = TRUE)
  dir.create(file.path(code_dir, "data"))
  dir.create(file.path(code_dir, "expected"))
  root <- project_root()
  for (f in c("Project.toml", "Manifest.toml", "bocpd.jl", "variance.jl", "reproduce_bundle.jl")) {
    file.copy(file.path(root, "julia", f), file.path(code_dir, if (f == "reproduce_bundle.jl") "reproduce.jl" else f), overwrite = TRUE)
  }
  write.csv(tables$returns, file.path(code_dir, "data", paste0(iso3, "_returns.csv")), row.names = FALSE, na = "")
  cfg <- country_config(iso3, tables$country$ccy[1])
  write_json_file(list(
    iso3 = iso3, ccy = tables$country$ccy[1], name = tables$country$name[1],
    settings = cfg$settings, bocpd = cfg$config$bocpd, anchor_areas = cfg$config$anchor_areas,
    build = list(build_id = as.integer(build$build_id[1]), built_at = build$built_at[1],
                 data_end = build$data_end[1], config_hash = build$config_hash[1],
                 code_hash = build$code_hash[1], engine_version = build$engine_version[1])
  ), file.path(code_dir, "settings.json"))
  write.csv(tables$regimes, file.path(code_dir, "expected", paste0(iso3, "_regimes.csv")), row.names = FALSE, na = "")
  write.csv(tables$online, file.path(code_dir, "expected", paste0(iso3, "_online.csv")), row.names = FALSE, na = "")
  code_files <- sort(list.files(code_dir, recursive = TRUE))
  write_json_file(country_manifest(tables, build, c(code_files, "manifest.json", "README.md")), file.path(code_dir, "manifest.json"))
  writeLines(country_readme(tables, build, code = TRUE), file.path(code_dir, "README.md"))
  zip_dir(code_dir, file.path(outdir, paste0(iso3, "_code.zip")))

  invisible(c(file.path(outdir, paste0(iso3, "_data.zip")), file.path(outdir, paste0(iso3, "_code.zip"))))
}

global_manifest <- function(build, files) {
  list(
    site = "Exchange rate regimes",
    scope = "all countries",
    build_id = as.integer(build$build_id[1]), built_at = build$built_at[1], data_end = build$data_end[1],
    config_hash = build$config_hash[1], code_hash = build$code_hash[1], engine_version = build$engine_version[1],
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    files = files
  )
}

global_readme <- function(build, code = FALSE) {
  paste0(
    "# Exchange rate regimes — ", if (code) "full source code" else "all-country data", "\n\n",
    "Data through: ", build$data_end[1], "\n",
    "Build: ", build$build_id[1], " (", substr(build$built_at[1], 1, 10), ")\n",
    "Engine: ", build$engine_version[1], "\n\n",
    if (code) paste0(
      "## Build the site\n\n",
      "Requires Julia 1.12, Quarto and the R packages listed in `README.md`.\n\n",
      "```sh\n",
      "julia --project=julia julia/build.jl\n",
      "quarto render\n",
      "```\n\n",
      "The first command downloads BIS data and writes `data/err.sqlite`; the second\n",
      "renders every page from that database.\n"
    ) else paste0(
      "The zip contains one CSV per database table. Dates are ISO `YYYY-MM-DD`;\n",
      "missing numbers are empty. `manifest.json` records the build identifiers.\n"
    )
  )
}

make_global_downloads <- function(con, build) {
  outdir <- getwd()

  data_dir <- tempfile("err_all_"); dir.create(data_dir)
  on.exit(unlink(data_dir, recursive = TRUE), add = TRUE)
  for (t in c("builds", "settings", "countries", "map_countries", "events", "rates", "returns",
              "regimes", "breaks", "online", "alerts", "status", "revisions")) {
    write.csv(q(con, paste0("SELECT * FROM ", t)), file.path(data_dir, paste0(t, ".csv")), row.names = FALSE, na = "")
  }
  data_files <- sort(list.files(data_dir))
  write_json_file(global_manifest(build, c(data_files, "manifest.json", "README.md")), file.path(data_dir, "manifest.json"))
  writeLines(global_readme(build, code = FALSE), file.path(data_dir, "README.md"))
  zip_dir(data_dir, file.path(outdir, "err_data.zip"))

  code_dir <- tempfile("err_src_"); dir.create(code_dir)
  on.exit(unlink(code_dir, recursive = TRUE), add = TRUE)
  root <- project_root()
  for (d in c("julia", "R", "templates", "docs", ".github")) {
    file.copy(file.path(root, d), code_dir, recursive = TRUE)
  }
  for (f in c("config.yml", "_quarto.yml", "index.qmd", "about.qmd", "methods.qmd",
              "subscribe.qmd", "styles.css", "err.bib", "README.md", ".gitignore")) {
    file.copy(file.path(root, f), file.path(code_dir, f), overwrite = TRUE)
  }
  write_json_file(list(
    build = list(build_id = as.integer(build$build_id[1]), built_at = build$built_at[1],
                 data_end = build$data_end[1], config_hash = build$config_hash[1],
                 code_hash = build$code_hash[1], engine_version = build$engine_version[1]),
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  ), file.path(code_dir, "BUILD_INFO.json"))
  writeLines(global_readme(build, code = TRUE), file.path(code_dir, "README_BUNDLE.md"))
  zip_dir(code_dir, file.path(outdir, "err_code.zip"))

  invisible(c(file.path(outdir, "err_data.zip"), file.path(outdir, "err_code.zip")))
}
