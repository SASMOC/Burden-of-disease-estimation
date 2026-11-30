# =============================================================================
# 08_update_workbook.R - write national results next to the mapping in the
# 'unique_interventions' sheet (columns G onward)
# =============================================================================
# The workbook contains pivot tables (column A of this sheet is PivotTable1),
# which openxlsx/openpyxl would drop on save. So the .xlsx package is edited
# directly: only this sheet's XML and the cell-style list change; every other
# part is copied byte for byte. A timestamped backup is written first.
# =============================================================================

xml_esc <- function(x) x |> str_replace_all("&", "&amp;") |> str_replace_all("<", "&lt;") |> str_replace_all(">", "&gt;")
col_letter <- function(i) { s <- ""; while (i > 0) { r <- (i - 1) %% 26; s <- paste0(LETTERS[r + 1], s); i <- (i - 1) %/% 26 }; s }

update_source_workbook <- function(inp, bod, att) {
  wbf <- CFG$workbook
  if (file.exists(file.path(dirname(wbf), paste0("~$", basename(wbf)))))
    warning("Excel lock file present - close the workbook in Excel WITHOUT saving after this step, then reopen.")
  bak <- file.path(CFG$cache_dir, paste0("workbook_backup_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx"))
  file.copy(wbf, bak)

  # ---- values per intervention row -------------------------------------------
  L <- bod$long |> filter(level == "national", group_type == "Intervention")
  memo <- new.env()
  g <- function(ms, src, what = "value") {          # named vector by intervention no (memoised)
    k <- paste(ms, src, what)
    if (is.null(memo[[k]])) memo[[k]] <- L |> filter(measure == ms, source == src) |>
      dplyr::select(no, v = all_of(what)) |> deframe()
    memo[[k]]
  }
  map <- inp$map
  dwl <- read_csv(file.path(CFG$input_dir, paste0("condition_dw_lookup", CFG$tag, ".csv")), show_col_types = FALSE) |>
    left_join(inp$dw_table, by = "health_state")
  prof <- att$profile |> filter(str_starts(gid, "I")) |> mutate(no = as.integer(str_sub(gid, 2)))
  sha3 <- if (!is.null(att$sha)) as_tibble(att$sha$national) |> filter(str_starts(gid, "I")) |>
    mutate(no = as.integer(str_sub(gid, 2))) else tibble(no = integer(), sha_patients = numeric(), sha_facilities = numeric())
  has_bayes <- any(L$source == "Bayesian")

  cols <- list(
    list("SHA surgeries (claims)", function(n) map$sha_surgeries[n], "n"),
    list("SHA patient episodes (claims)", function(n) map$sha_episodes[n], "n"),
    list("SHA households (claims)", function(n) map$sha_households[n], "n"),
    list(sprintf("SHA patient episodes/yr (annualised, %d months)", CFG$sha_months), function(n) map$sha_episodes[n] * 12 / CFG$sha_months, "n"),
    list("GBD health state (DW)", function(n) dwl$health_state[match(n, dwl$no)], "t"),
    list("Disability weight", function(n) dwl$dw_mean[match(n, dwl$no)], "d"))
  add <- function(h, f, k) cols[[length(cols) + 1]] <<- list(h, f, k)
  # morbidity and mortality under every method, each with its 95% CI
  for (ms in c("cases", "deaths")) {
    lab <- if (ms == "cases") "Morbidity cases/yr" else "Mortality deaths/yr"
    for (m in METHODS) {
      add(paste(lab, "-", SRC_LAB[[m]]), local({x <- ms; mm <- m; function(n) g(x, mm)[as.character(n)]}), "n")
      add(paste(lab, "-", SRC_LAB[[m]], "95% CI lower"), local({x <- ms; mm <- m; function(n) g(x, mm, "lo")[as.character(n)]}), "n")
      add(paste(lab, "-", SRC_LAB[[m]], "95% CI upper"), local({x <- ms; mm <- m; function(n) g(x, mm, "hi")[as.character(n)]}), "n")
    }
  }
  # every measure: triangulated (min-max) and Bayesian (95% CrI)
  for (ms in names(MEAS_LAB)) {
    k <- if (ms %in% MEASURES) "n" else "d"
    add(paste(MEAS_LAB[[ms]], "- Triangulated"), local({x <- ms; function(n) g(x, "Triangulated")[as.character(n)]}), k)
    add(paste(MEAS_LAB[[ms]], "- Triangulated lower 95% (selected source)"), local({x <- ms; function(n) g(x, "Triangulated", "lo")[as.character(n)]}), k)
    add(paste(MEAS_LAB[[ms]], "- Triangulated upper 95% (selected source)"), local({x <- ms; function(n) g(x, "Triangulated", "hi")[as.character(n)]}), k)
    if (has_bayes) {
      add(paste(MEAS_LAB[[ms]], "- M7 Bayesian"), local({x <- ms; function(n) g(x, "Bayesian")[as.character(n)]}), k)
      add(paste(MEAS_LAB[[ms]], "- M7 Bayesian 95% CrI lower"), local({x <- ms; function(n) g(x, "Bayesian", "lo")[as.character(n)]}), k)
      add(paste(MEAS_LAB[[ms]], "- M7 Bayesian 95% CrI upper"), local({x <- ms; function(n) g(x, "Bayesian", "hi")[as.character(n)]}), k)
    }
  }
  ts <- L |> filter(source == "Triangulated", measure %in% c("cases", "deaths")) |> dplyr::select(no, measure, tri_source)
  add("Triangulated source - morbidity", function(n) SRC_LAB[ts$tri_source[ts$no == n & ts$measure == "cases"][1]], "t")
  add("Triangulated source - mortality", function(n) SRC_LAB[ts$tri_source[ts$no == n & ts$measure == "deaths"][1]], "t")
  add("Claims: SHA3 condition patients/yr (Mar-Dec 2025, annualised)", function(n) g("cases", "Claims_SHA3")[as.character(n)], "n")
  add("Morbidity cases/yr - Median M1-M5", function(n) g("cases", "Median_M1_M5")[as.character(n)], "n")
  if (has_bayes) {
    bst <- L |> distinct(no, bayes_status_cases, bayes_status_deaths)
    add("M7 Bayesian model - morbidity", function(n) bst$bayes_status_cases[match(n, bst$no)], "t")
    add("M7 Bayesian model - mortality", function(n) bst$bayes_status_deaths[match(n, bst$no)], "t")
  }
  add("SHA episodes/yr as % of triangulated target pop",
      function(n) (map$sha_episodes[n] * 12 / CFG$sha_months) / g("cases", "Triangulated")[as.character(n)], "p")
  for (h in setdiff(names(prof), c("gid", "no")))
    add(paste("Tracker:", str_replace_all(h, "_", " ")), local({hh <- h; function(n) prof[[hh]][match(n, prof$no)]}),
        if (h == "top3_counties") "t" else if (str_detect(h, "pct|median")) "d" else "n")
  add("SHA3 patients with condition (Mar-Dec 2025)", function(n) sha3$sha_patients[match(n, sha3$no)], "n")
  add("SHA3 facilities seeing condition", function(n) sha3$sha_facilities[match(n, sha3$no)], "n")

  # ---- edit the package ---------------------------------------------------------
  tmp <- tempfile("xlsx_"); dir.create(tmp)
  files <- utils::unzip(wbf, list = TRUE)$Name
  utils::unzip(wbf, exdir = tmp)
  # locate the sheet XML of CFG$sheet
  wbx <- read_file(file.path(tmp, "xl/workbook.xml"))
  rid <- str_match(wbx, sprintf('<sheet name="%s"[^>]*r:id="(rId\\d+)"', CFG$sheet))[, 2]
  rels <- read_file(file.path(tmp, "xl/_rels/workbook.xml.rels"))
  target <- str_match(rels, sprintf('Id="%s"[^>]*Target="([^"]+)"|Target="([^"]+)"[^>]*Id="%s"', rid, rid))
  target <- na.omit(target[1, 2:3])[1]
  sheet_path <- file.path(tmp, "xl", str_remove(target, "^/?xl/"))

  # styles: bold wrapped header, wrapped text, #,##0 / #,##0.00 / 0.0%
  st <- read_file(file.path(tmp, "xl/styles.xml"))
  xfs_block <- str_match(st, "(?s)<cellXfs count=\"\\d+\">(.*?)</cellXfs>")[, 2]
  xfs <- str_extract_all(xfs_block, "<xf [^>]*?(?:/>|>.*?</xf>)")[[1]]
  bold_font <- which(str_detect(str_extract_all(str_match(st, "(?s)<fonts[^>]*>(.*?)</fonts>")[, 2], "<font>.*?</font>|<font/>")[[1]], "<b/>") &
                       !str_detect(str_extract_all(str_match(st, "(?s)<fonts[^>]*>(.*?)</fonts>")[, 2], "<font>.*?</font>|<font/>")[[1]], "FFFFFFFF"))[1] - 1
  want <- c(
    h = sprintf('<xf numFmtId="0" fontId="%d" fillId="0" borderId="0" xfId="0" applyFont="1" applyAlignment="1"><alignment vertical="center" wrapText="1"/></xf>', bold_font),
    t = '<xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0" applyAlignment="1"><alignment vertical="top" wrapText="1"/></xf>',
    n = '<xf numFmtId="3" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"><alignment vertical="top"/></xf>',
    d = '<xf numFmtId="4" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"><alignment vertical="top"/></xf>',
    p = '<xf numFmtId="10" fontId="0" fillId="0" borderId="0" xfId="0" applyNumberFormat="1"><alignment vertical="top"/></xf>')
  new_xf <- want[!want %in% xfs]
  if (length(new_xf)) {
    xfs <- c(xfs, new_xf)
    st <- st |> str_replace("<cellXfs count=\"\\d+\">", sprintf('<cellXfs count="%d">', length(xfs))) |>
      str_replace("</cellXfs>", paste0(paste(new_xf, collapse = ""), "</cellXfs>"))
    write_file(st, file.path(tmp, "xl/styles.xml"))
  }
  S <- setNames(match(want, xfs) - 1, names(want))

  sh <- read_file(sheet_path)
  ncol_new <- length(cols); first <- 7; last <- first + ncol_new - 1
  letters_new <- vapply(first:last, col_letter, "")
  cell <- function(ref, v, k) {
    if (is.null(v) || length(v) == 0 || is.na(v)) return("")
    if (k %in% c("t", "h")) sprintf('<c r="%s" s="%d" t="inlineStr"><is><t xml:space="preserve">%s</t></is></c>', ref, S[[k]], xml_esc(as.character(v)))
    else if (is.finite(as.numeric(v))) sprintf('<c r="%s" s="%d"><v>%s</v></c>', ref, S[[k]], format(round(as.numeric(v), 6), scientific = FALSE, trim = TRUE))
    else ""
  }
  rows <- str_match_all(sh, "(?s)<row r=\"(\\d+)\"([^>]*)>(.*?)</row>")[[1]]
  new_rows <- vapply(seq_len(nrow(rows)), function(i) {
    r <- as.integer(rows[i, 2])
    body <- str_remove_all(rows[i, 4], "<c r=\"(?:[G-Z]|[A-Z]{2})\\d+\"[^>]*?(?:/>|>.*?</c>)")
    extra <- if (r == 1) paste(mapply(function(L, cdef) cell(paste0(L, 1), cdef[[1]], "h"), letters_new, cols), collapse = "")
             else paste(mapply(function(L, cdef) cell(paste0(L, r), cdef[[2]](r - 1), cdef[[3]]), letters_new, cols), collapse = "")
    attrs <- str_replace(rows[i, 3], 'spans="[^"]*"', sprintf('spans="1:%d"', last))
    sprintf('<row r="%d"%s>%s%s</row>', r, attrs, body, extra)
  }, "")
  pos <- str_locate_all(sh, "(?s)<row r=\"\\d+\"[^>]*>.*?</row>")[[1]]
  sh <- paste0(str_sub(sh, 1, pos[1, 1] - 1), paste(new_rows, collapse = ""), str_sub(sh, pos[nrow(pos), 2] + 1))
  sh <- str_replace(sh, '<dimension ref="[^"]*"/>', sprintf('<dimension ref="A1:%s%d"/>', col_letter(last), nrow(rows)))
  sh <- str_remove_all(sh, '<col min="(?:[7-9]|[1-9]\\d+)" [^>]*/>')
  sh <- str_replace(sh, "</cols>", sprintf('<col min="%d" max="%d" width="16" customWidth="1"/></cols>', first, last))
  write_file(sh, sheet_path)

  out <- tempfile(fileext = ".xlsx")
  zip::zip(out, files = files, root = tmp, mode = "mirror")
  # sanity check: reopen the edited sheet and compare the untouched parts
  chk <- read_excel(out, sheet = CFG$sheet, range = cell_cols("A:F"))
  stopifnot(nrow(chk) == nrow(inp$map))
  file.copy(out, wbf, overwrite = TRUE)
  unlink(tmp, recursive = TRUE)
  cat(sprintf("  %s updated: %d columns (G-%s); backup %s\n", CFG$sheet, ncol_new, col_letter(last), bak))
}
