# =============================================================================
# R/29_diagnostics.R - model diagnostics and sensitivity for the dashboard
# -----------------------------------------------------------------------------
# Writes dashboard/lib/diag.js from results already saved by a run (no refit):
#   * the methods on their own, before other data sources are added
#   * what the other sources add
#   * how closely the Bayesian fits reproduce the counts they were given
#   * held-out error of the death model and the forecast back-test
# Run after a rebuild: Rscript R/29_diagnostics.R
# =============================================================================
bod_diagnostics <- function(dir = "dashboard") {
  suppressMessages(library(data.table))
  key <- function(x) sub("^nairobicity$", "nairobi", gsub("[^a-z]", "", tolower(sub(" County$", "", x))))
  l <- readLines(file.path(dir, "index.html"), warn = FALSE, encoding = "UTF-8")
  D <- jsonlite::fromJSON(sub(";\\s*$", "", sub("^const D = ", "", l[grep("^const D = ", l)])), simplifyVector = FALSE)
  CK <- vapply(D$counties, function(c) key(c$name), "")
  nodes <- rbindlist(lapply(D$nodes, function(n) data.table(id = n$id, parent = if (is.null(n$parent)) NA_character_ else n$parent)))
  CO <- rbindlist(lapply(D$cond, function(c) data.table(cond = tolower(c$code), code = c$code, unit = c$unit,
    name = if (is.null(c$name)) c$code else c$name, sc = if (is.null(c$sc) || !nzchar(c$sc)) "Health records only" else c$sc)))
  up <- function(u) { out <- "ALL"; while (!is.na(u) && u %in% nodes$id) { out <- c(out, u); u <- nodes$parent[match(u, nodes$id)] }; unique(out) }
  cn <- rbindlist(lapply(unique(CO$unit), function(u) data.table(unit = u, node = up(u))))
  cn <- merge(CO[, .(cond, unit)], cn, by = "unit", allow.cartesian = TRUE)[, .(cond, node)]
  num <- function(v) { v <- round(v, 1); v[!is.finite(v)] <- NA; v }

  # ---- 1. methods on their own (engine output, before any other source) ------
  M <- c("Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6", "M5_MOH718")
  E <- as.data.table(readRDS("Cache/bod_county_estimates.rds")$est)
  E[, `:=`(cond = tolower(cond), ck = key(ck))]
  R <- merge(E[method %in% M, .(cond, ck, method, cases, deaths)], cn, by = "cond", allow.cartesian = TRUE)
  R <- R[, .(cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE)), by = .(node, method, ck)]
  sens <- lapply(split(R, R$node), function(s) {
    f <- function(v) lapply(M, function(m) { z <- s[method == m]; num(fcoalesce(z[[v]][match(CK, z$ck)], 0)) })
    list(cases = f("cases"), deaths = f("deaths"))
  })

  # ---- 2. what the other sources add -----------------------------------------
  tri <- as.data.table(arrow::read_parquet("Outputs/bod_condition_county_all_metrics.parquet"))[method == "Triangulated"]
  tri <- tri[, .(cond = tolower(cond), ck = key(ck), tc = cases, td = deaths)]
  four <- E[method %in% c("M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6"),
            .(bc = median(cases), bd = median(deaths)), by = .(cond, ck)]
  x <- merge(tri, four, by = c("cond", "ck"), all = TRUE)
  for (v in c("tc", "td", "bc", "bd")) set(x, which(is.na(x[[v]])), v, 0)
  x <- x[, .(tc = sum(tc), td = sum(td), bc = sum(bc), bd = sum(bd)), by = cond]
  x[, sc := CO$sc[match(cond, CO$cond)]][is.na(sc), sc := "Health records only"]
  s <- merge(x, cn, by = "cond", allow.cartesian = TRUE)[, .(n = .N, bc = sum(bc), tc = sum(tc), bd = sum(bd), td = sum(td)), by = .(node, sc)]
  src <- lapply(split(s, s$node), function(z) lapply(seq_len(nrow(z)), function(i)
    list(z$sc[i], z$n[i], num(z$bc[i]), num(z$tc[i]), num(z$bd[i]), num(z$td[i]))))

  # ---- 3. Bayesian: fitted counts against the counts given to the model ------
  fitted <- unique(E[method == "Bayesian"]$cond)
  files <- file.path("Cache/bayes_cells", paste0(fitted, ".rds"))
  files <- files[file.exists(files)]
  b <- rbindlist(lapply(files, function(p) { k <- readRDS(p); n <- uniqueN(k$cells$Year)
    data.table(cond = tolower(sub("\\.rds$", "", basename(p))), fed = sum(k$cells$records_cases) / n, fit = sum(k$cells$cases) / n) }))
  w <- as.data.table(readRDS("Cache/bod_bayes_cache.rds"))[metric == "cases", .(cond = tolower(cond), width = (upper - lower) / estimate)]
  b <- merge(b, w, by = "cond", all.x = TRUE)
  b <- merge(b, CO[, .(cond, code, name, unit)], by = "cond")
  bayes <- list(conditions = nrow(CO), fitted = nrow(b),
                rows = lapply(seq_len(nrow(b)), function(i) list(b$code[i], b$name[i], b$unit[i], num(b$fed[i]), num(b$fit[i]), round(b$width[i], 3))))

  # ---- 4 and 5. held-out tests already run by the pipeline --------------------
  rows <- function(f) if (file.exists(f)) { z <- fread(f); lapply(seq_len(nrow(z)), function(i) as.list(z[i])) } else list()
  val <- "Outputs/bod_codem_validation.csv"; bt <- "Outputs/bod_forecast_interval_test_2025.csv"
  out <- list(methods = M, sens = sens, src = src, bayes = bayes, codem = rows(val), backtest = rows(bt),
              backtest_date = if (file.exists(bt)) format(file.mtime(bt), "%Y-%m-%d") else NA)
  js <- jsonlite::toJSON(out, auto_unbox = TRUE, na = "null", null = "null", digits = 6)
  writeLines(paste0("window.DIAG = ", gsub("</", "<\\/", js, fixed = TRUE), ";"), file.path(dir, "lib", "diag.js"), useBytes = TRUE)
  cat(sprintf("[diagnostics] %s | %.1f MB | Bayesian fits %d of %d conditions\n", file.path(dir, "lib", "diag.js"),
              file.size(file.path(dir, "lib", "diag.js")) / 1e6, nrow(b), nrow(CO)))
  invisible(out)
}
if (sys.nframe() == 0L) bod_diagnostics()
