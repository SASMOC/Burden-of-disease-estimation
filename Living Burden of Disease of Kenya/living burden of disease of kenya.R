# =============================================================================
# Living Burden of Disease of Kenya  (Shiny app)
# -----------------------------------------------------------------------------
# Run in RStudio: open this file and click "Run App".
# Workflow: 1 Data -> 2 Additional data -> 3 Condition & parameters ->
#           4 Method -> 5 Results -> 6 Compare methods
# Methods : M0 KHIS aggregate capture-recapture (Chapman) triangulation
#           M1 weight by level 2-6 reporting rate
#           M2 weight by level 4-6 facilities
#           M3 weight by probable bed capacity
#           M4 weight by probable facility catchment population
#           M5 Bayesian hierarchical (INLA BYM2; empirical-Bayes fallback)
#           + Triangulated (mixture of M0-M4 draws)
# =============================================================================

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(DT); library(plotly); library(leaflet)
  library(sf); library(dplyr); library(tidyr); library(readr); library(readxl)
  library(janitor); library(stringr); library(ggplot2); library(openxlsx)
  library(matrixStats)
})

options(shiny.maxRequestSize = 2000 * 1024^2, scipen = 999)

# ---------------------------------------------------------------- constants --
AGE_LEVELS <- c("0-1","1-4","5-9","10-14","15-19","20-24","25-29","30-34",
                "35-39","40-44","45-49","50-54","55-59","60-64","65-69",
                "70-74","75-79","80+")
AGE_START  <- c(0,1,5,10,15,20,25,30,35,40,45,50,55,60,65,70,75,80)
METHODS <- c(M0 = "Method 0: KHIS aggregate capture-recapture",
             M1 = "Method 1: weight by level 2-6 reporting rate",
             M2 = "Method 2: weight by level 4-6 facilities",
             M3 = "Method 3: weight by probable bed capacity",
             M4 = "Method 4: weight by probable catchment population",
             M5 = "Method 5: Bayesian hierarchical",
             TRI = "Triangulated (M0-M4)")

# ------------------------------------------------------------------ helpers --
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || all(is.na(a))) b else a

county_key <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("\\b(county|city)\\b", "", x)
  gsub("[^a-z]", "", x)
}

# Excel-corrupted age labels ("4-Jan" = 1-4, "9-May" = 5-9, "14-Oct" = 10-14)
std_age <- function(x) {
  x <- trimws(as.character(x))
  out <- dplyr::case_when(
    x %in% c("<1","0-1","0 - 1","0-Jan","<1 year") ~ "0-1",
    x %in% c("4-Jan","1-4","01-Apr","1 - 4") ~ "1-4",
    x %in% c("9-May","5-9","05-Sep","5 - 9") ~ "5-9",
    x %in% c("14-Oct","10-14","10 - 14") ~ "10-14",
    x %in% c("80+","80-84","85-89","90-94","95+","85+") ~ "80+",
    TRUE ~ gsub("\\s", "", x))
  out
}

age_from_years <- function(a) {
  as.character(cut(a, breaks = c(-Inf, AGE_START[-1], Inf), labels = AGE_LEVELS,
                   right = FALSE))
}

std_sex <- function(x) {
  x <- tolower(trimws(as.character(x)))
  dplyr::case_when(x %in% c("m","male") ~ "male", x %in% c("f","female") ~ "female",
                   TRUE ~ NA_character_)
}

std_mode <- function(x) {
  x <- tolower(trimws(as.character(x)))
  dplyr::case_when(grepl("morb", x) ~ "Morbidity",
                   grepl("mort|bid|unknown", x) ~ "Mortality", TRUE ~ NA_character_)
}

# Summarise a draws matrix (rows x B) into est / lo / hi
sum_draws <- function(M) {
  M <- as.matrix(M)
  q <- matrix(matrixStats::rowQuantiles(M, probs = c(0.025, 0.975), na.rm = TRUE, drop = FALSE), nrow = nrow(M))
  data.frame(est = rowMeans(M, na.rm = TRUE), lo = q[, 1], hi = q[, 2])
}

# Aggregate draws by group ids (vector), returns list(keys, M)
agg_draws <- function(M, g) {
  g <- as.character(g)
  R <- rowsum(M, g, reorder = FALSE)
  list(keys = rownames(R), M = R)
}

read_any <- function(path, name = path) {
  ext <- tolower(tools::file_ext(name))
  switch(ext,
    rds = readRDS(path),
    csv = suppressMessages(readr::read_csv(path, show_col_types = FALSE, guess_max = 20000)),
    xls = , xlsx = readxl::read_excel(path),
    stop("Unsupported file type: ", ext))
}

# --------------------------------------------------- cleaning of df_dfs ------
# Mirrors the df_dfs pipeline (Bayesian_code.R): clean_names, year filter,
# age groups, gender/mode/county harmonisation, KEPH level code.
clean_df_dfs <- function(df, years = 2022:2025, county_ref = NULL,
                         extra_facility_patch = TRUE) {
  rep <- list(rows_in = nrow(df))
  df <- janitor::clean_names(as.data.frame(df))
  nm <- names(df)
  pick <- function(...) { c <- intersect(c(...), nm); if (length(c)) c[1] else NA_character_ }

  cn <- list(
    county = pick("county", "county_of_occurrence", "mccod_county_of_occurrence"),
    year   = pick("year", "m_mc_co_d_year_of_occurrence"),
    sex    = pick("gender", "sex", "m_mc_co_d_sex"),
    age    = pick("age_years"),
    mode   = pick("m_mc_co_d_reporting_mode", "reporting_mode", "mode"),
    keph   = pick("keph_level_name", "keph_level"),
    code   = pick("final_code", "cleaned_code", "code"),
    facc   = pick("organisation_unit_code", "facility_code"),
    facn   = pick("organisation_unit_name", "facility_name"))
  miss <- names(cn)[is.na(unlist(cn)) & names(cn) %in% c("county","year","sex","age","mode","keph")]
  if (length(miss)) stop("Tracker data is missing required column(s): ",
                         paste(miss, collapse = ", "),
                         ". Expected df_dfs-style names (county, year, gender, age_years, ",
                         "m_mc_co_d_reporting_mode, keph_level_name).")

  d <- data.frame(
    county = as.character(df[[cn$county]]),
    year   = suppressWarnings(as.integer(df[[cn$year]])),
    gender = std_sex(df[[cn$sex]]),
    age_years = suppressWarnings(as.numeric(df[[cn$age]])),
    mode   = std_mode(df[[cn$mode]]),
    keph_level_name = as.character(df[[cn$keph]]),
    facility_code = if (!is.na(cn$facc)) as.character(df[[cn$facc]]) else NA_character_,
    facility_name = if (!is.na(cn$facn)) as.character(df[[cn$facn]]) else NA_character_,
    final_code = if (!is.na(cn$code)) tolower(as.character(df[[cn$code]])) else NA_character_,
    stringsAsFactors = FALSE)
  for (l in paste0("level", 1:6)) if (l %in% nm) d[[l]] <- as.character(df[[l]])
  rm(df); gc(verbose = FALSE)

  if (extra_facility_patch && !all(is.na(d$facility_name))) {
    patch <- list(
      "Brimaxa Hospital Limited"        = c("Busia", NA, "Level 4"),
      "Tenri"                           = c("Embu", "2512", "Level 2"),
      "Maisha Medical Clinic (Mbita)"   = c("Homa Bay", "22273", "Level 2"),
      "Esikoma Community Hospital"      = c("Busia", "30602", "Level 3"))
    for (f in names(patch)) {
      i <- which(d$facility_name == f); if (!length(i)) next
      p <- patch[[f]]
      d$county[i] <- p[1]; if (!is.na(p[2])) d$facility_code[i] <- p[2]
      d$keph_level_name[i] <- p[3]
    }
  }

  # county harmonisation to the shapefile
  if (!is.null(county_ref)) {
    m <- match(county_key(d$county), county_key(county_ref))
    d$county <- county_ref[m]
  }
  d$keph_level_code <- suppressWarnings(as.integer(sub(".*([2-6]).*", "\\1", d$keph_level_name)))
  d$keph_level_code[!d$keph_level_code %in% 2:6] <- NA
  d$age_group <- factor(age_from_years(d$age_years), levels = AGE_LEVELS)

  rep$out_year   <- sum(!(d$year %in% years))
  d <- d[d$year %in% years, ]
  rep$no_sex     <- sum(is.na(d$gender));         d <- d[!is.na(d$gender), ]
  rep$no_age     <- sum(is.na(d$age_group));      d <- d[!is.na(d$age_group), ]
  rep$no_county  <- sum(is.na(d$county));         d <- d[!is.na(d$county), ]
  rep$no_mode    <- sum(is.na(d$mode));           d <- d[!is.na(d$mode), ]
  rep$no_level   <- sum(is.na(d$keph_level_code)); d <- d[!is.na(d$keph_level_code), ]
  d$age_group <- as.character(d$age_group)
  rep$rows_out <- nrow(d)
  attr(d, "report") <- rep
  d
}

cleaning_report_table <- function(d) {
  r <- attr(d, "report")
  data.frame(Step = c("Rows in", "Dropped: outside selected years", "Dropped: unknown/missing sex",
                      "Dropped: missing age", "Dropped: county not matched to shapefile",
                      "Dropped: unknown reporting mode", "Dropped: missing KEPH level (2-6)",
                      "Rows kept"),
             Rows = c(r$rows_in, r$out_year, r$no_sex, r$no_age, r$no_county,
                      r$no_mode, r$no_level, r$rows_out))
}

# ------------------------------------------------ reference data loaders -----
find_file <- function(cands) {
  # the app lives in its own sub-folder, so also look in the parent project folder
  for (p in c(cands, file.path("..", cands))) if (file.exists(p)) return(p)
  NA_character_
}

load_shape <- function(path) {
  s <- sf::st_read(path, quiet = TRUE)
  nmcol <- intersect(c("NAME_1", "county", "COUNTY", "name"), names(s))[1]
  s <- s[, nmcol]; names(s)[1] <- "county"
  s$county <- as.character(s$county)
  s <- s[order(s$county), ]
  sf::st_make_valid(s)
}

harmonise_county <- function(x, ref) {
  if (is.null(ref)) return(x)
  ref[match(county_key(x), county_key(ref))]
}

# population + life expectancy: county, sex, age_group, year_le|year, life_expectancy, population
load_pop_le <- function(path, county_ref = NULL) {
  x <- janitor::clean_names(as.data.frame(read_any(path)))
  yc <- intersect(c("year_le", "year"), names(x))[1]
  sc <- intersect(c("sex", "gender"), names(x))[1]
  out <- data.frame(county = harmonise_county(x$county, county_ref), gender = std_sex(x[[sc]]),
                    age_group = std_age(x$age_group), year = as.integer(x[[yc]]),
                    pop = as.numeric(x$population),
                    le = if ("life_expectancy" %in% names(x)) as.numeric(x$life_expectancy) else NA_real_,
                    stringsAsFactors = FALSE)
  out <- out[!is.na(out$gender) & !is.na(out$county) & out$age_group %in% AGE_LEVELS, ]
  out |> group_by(county, gender, age_group, year) |>
    summarise(pop = sum(pop, na.rm = TRUE), le = mean(le, na.rm = TRUE), .groups = "drop")
}

# facility weights: county, Keph level, and the four weight columns
load_weights <- function(path, county_ref = NULL) {
  w <- as.data.frame(read_any(path)); nm <- names(w)
  g <- function(pat) nm[grep(pat, nm, ignore.case = TRUE)][1]
  data.frame(
    county = harmonise_county(w[[g("^county$")]], county_ref),
    level  = as.integer(sub(".*([2-6]).*", "\\1", w[[g("keph")]])),
    w1 = suppressWarnings(as.numeric(w[[g("weights_by_facility")]])),
    w2 = suppressWarnings(as.numeric(w[[g("level_4_6")]])),
    w3 = suppressWarnings(as.numeric(w[[g("bedcapacity")]])),
    w4 = suppressWarnings(as.numeric(w[[g("weight_by_catchment")]])),
    stringsAsFactors = FALSE)
}

# ------------------------------------------------------ estimation engine ---
# Observed counts by county-year-sex-age-level-mode for the selected condition
build_counts <- function(d, cond = NULL) {
  if (!is.null(cond) && length(cond$values)) {
    if (cond$type == "prefix") {
      pre <- tolower(trimws(cond$values))
      keep <- if (isTRUE(cond$exact)) (d$final_code %in% pre)
              else Reduce(`|`, lapply(pre, function(p) startsWith(d$final_code %||% "", p)))
      d <- d[which(keep), ]
    } else if (cond$col %in% names(d)) {
      d <- d[d[[cond$col]] %in% cond$values, ]
    }
  }
  d$level <- d$keph_level_code
  d |> dplyr::group_by(county, year, gender, age_group, level, mode) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |> as.data.frame()
}

# final_code -> description (modal deepest hierarchy label) and record count
code_lookup <- function(d) {
  lv <- rev(paste0("level", 1:6)); lv <- lv[lv %in% names(d)]
  base <- d[!is.na(d$final_code) & nzchar(d$final_code), ]
  n <- sort(table(base$final_code), decreasing = TRUE)
  out <- data.frame(code = names(n), n = as.integer(n), label = NA_character_, stringsAsFactors = FALSE)
  if (length(lv)) {
    for (l in lv) {
      x <- base[!is.na(base[[l]]) & nzchar(base[[l]]), c("final_code", l)]
      if (!nrow(x)) next
      m <- x |> dplyr::group_by(final_code, lab = .data[[l]]) |> dplyr::summarise(k = dplyr::n(), .groups = "drop") |>
        dplyr::arrange(final_code, dplyr::desc(k)) |> dplyr::distinct(final_code, .keep_all = TRUE)
      i <- is.na(out$label); out$label[i] <- m$lab[match(out$code[i], m$final_code)]
      if (!anyNA(out$label)) break
    }
  }
  out$label[is.na(out$label)] <- "(no description)"
  out
}

make_grid <- function(pople, years, counties) {
  g <- pople[pople$year %in% years & pople$county %in% counties, ]
  g <- g[order(g$county, g$year, g$gender, g$age_group), ]
  g$sid <- paste(g$county, g$year, g$gender, g$age_group, sep = "|")
  g$le[!is.finite(g$le)] <- NA
  g
}

ini_mat <- function(grid, B) matrix(0, nrow(grid), B)

# Fill NA weights: county-level for M2/M3, national median as last resort
prep_weights <- function(W, method) {
  col <- c(M1 = "w1", M2 = "w2", M3 = "w3", M4 = "w4")[[method]]
  w <- data.frame(county = W$county, level = W$level, w = W[[col]])
  if (method %in% c("M2", "M3")) {
    cw <- w |> group_by(county) |> summarise(cw = suppressWarnings(first(na.omit(w))), .groups = "drop")
    w <- w |> select(county, level) |> left_join(cw, by = "county") |> rename(w = cw)
    if (method == "M2") w <- w[w$level >= 4, ]
  }
  med <- median(w$w, na.rm = TRUE); if (!is.finite(med)) med <- 1
  w$w[is.na(w$w) | w$w <= 0] <- med
  w$w <- pmin(w$w, 1)
  w
}

# Deterministic weighting method (M1-M4) -> draws on grid
weight_method <- function(cnt, grid, W, method, B, sd_logit = 0.10) {
  w <- prep_weights(W, method)
  key_w <- paste(w$county, w$level)
  Z <- matrix(rnorm(nrow(w) * B), nrow(w), B)
  lw <- qlogis(pmin(pmax(w$w, 1e-4), 1 - 1e-4))
  Wm <- plogis(lw + sd_logit * Z)
  Wm[w$w >= 0.999, ] <- 1                     # fully reporting: no uncertainty
  out <- list()
  for (md in c("Morbidity", "Mortality")) {
    x <- cnt[cnt$mode == md, ]
    x$kw <- match(paste(x$county, x$level), key_w)
    x <- x[!is.na(x$kw), ]                      # method restricts levels (M2)
    M <- ini_mat(grid, B)
    if (nrow(x)) {
      D <- matrix(rpois(nrow(x) * B, rep(x$n, B)), nrow(x), B) / Wm[x$kw, , drop = FALSE]
      R <- rowsum(D, paste(x$county, x$year, x$gender, x$age_group, sep = "|"), reorder = FALSE)
      i <- match(rownames(R), grid$sid); ok <- !is.na(i)
      M[i[ok], ] <- R[ok, , drop = FALSE]
    }
    out[[md]] <- M
  }
  list(morb = out$Morbidity, mort = out$Mortality)
}

# Observed (unadjusted) matrix on grid
observed_vec <- function(cnt, grid, md) {
  x <- cnt[cnt$mode == md, ] |> group_by(county, year, gender, age_group) |>
    summarise(n = sum(n), .groups = "drop")
  v <- numeric(nrow(grid))
  i <- match(paste(x$county, x$year, x$gender, x$age_group, sep = "|"), grid$sid)
  v[i[!is.na(i)]] <- x$n[!is.na(i)]
  v
}

# ---- Method 0: capture-recapture (Chapman) tracker x KHIS aggregate ---------
# agg: data.frame(county, year, cases, [facility_code], [rate 0-100 or 0-1])
chapman_cy <- function(d_morb, agg) {
  t_cy <- d_morb |> group_by(county, year) |> summarise(n1 = sum(n), .groups = "drop")
  a <- agg
  if (!"rate" %in% names(a)) a$rate <- NA_real_
  a$rate <- ifelse(is.na(a$rate) | a$rate <= 0, 1, ifelse(a$rate > 1, a$rate / 100, a$rate))
  has_fac <- "facility_code" %in% names(a) && "facility_code" %in% names(d_morb) &&
    !all(is.na(a$facility_code))
  a_cy <- a |> group_by(county, year) |>
    summarise(n2 = sum(cases, na.rm = TRUE) / mean(rate, na.rm = TRUE), .groups = "drop")
  res <- full_join(t_cy, a_cy, by = c("county", "year"))
  res$n1[is.na(res$n1)] <- 0; res$n2[is.na(res$n2)] <- 0
  res$m <- pmin(res$n1, res$n2)
  if (has_fac) {
    tf <- d_morb |> group_by(county, year, facility_code) |> summarise(t = sum(n), .groups = "drop")
    af <- a |> mutate(facility_code = as.character(facility_code)) |>
      group_by(county, year, facility_code) |> summarise(a = sum(cases, na.rm = TRUE), .groups = "drop")
    ov <- inner_join(tf, af, by = c("county", "year", "facility_code")) |>
      group_by(county, year) |> summarise(mf = sum(pmin(t, a)), .groups = "drop")
    res <- left_join(res, ov, by = c("county", "year"))
    res$m <- ifelse(is.na(res$mf), res$m, pmin(res$mf, res$m)); res$mf <- NULL
  }
  res$N   <- (res$n1 + 1) * (res$n2 + 1) / (res$m + 1) - 1
  res$var <- (res$n1 + 1) * (res$n2 + 1) * (res$n1 - res$m) * (res$n2 - res$m) /
    ((res$m + 1)^2 * (res$m + 2))
  res$union <- res$n1 + res$n2 - res$m
  res
}

m0_method <- function(cnt, grid, agg, B) {
  cr <- chapman_cy(cnt[cnt$mode == "Morbidity", ], agg)
  cr <- cr[paste(cr$county, cr$year) %in% paste(grid$county, grid$year), ]
  Nb <- matrix(pmax(cr$union, cr$N + sqrt(pmax(cr$var, 0)) * rnorm(nrow(cr) * B)), nrow(cr), B)
  Nb[is.na(Nb)] <- 0
  key <- paste(cr$county, cr$year)
  gk  <- paste(grid$county, grid$year)
  gi  <- match(gk, key)
  res <- list()
  for (md in c("Morbidity", "Mortality")) {
    obs <- observed_vec(cnt, grid, md)
    tot <- tapply(observed_vec(cnt, grid, "Morbidity"), gk, sum)
    n1  <- as.numeric(tot[gk]); n1[is.na(n1)] <- 0
    M <- ini_mat(grid, B)
    ok <- !is.na(gi)
    # scale factor N_b / n1 (same factor for deaths: documented assumption)
    f <- matrix(0, nrow(grid), B)
    pos <- ok & n1 > 0
    f[pos, ] <- Nb[gi[pos], , drop = FALSE] / n1[pos]
    M <- obs * f
    if (md == "Morbidity") {           # counties with N>0 but no tracker cases: pop-share
      z <- ok & n1 == 0
      if (any(z)) {
        sh <- grid$pop / ave(grid$pop, gk, FUN = sum)
        M[z, ] <- Nb[gi[z], , drop = FALSE] * sh[z]
      }
    }
    res[[md]] <- M
  }
  list(morb = res$Morbidity, mort = res$Mortality, cr = cr, Nb = Nb)
}

# ---- Triangulation: equal-weight mixture of method draws --------------------
triangulate <- function(fits, B) {
  ms <- names(fits)
  pick <- sample(seq_along(ms), B, replace = TRUE)
  out <- list(morb = fits[[1]]$morb * 0, mort = fits[[1]]$mort * 0)
  for (k in seq_along(ms)) {
    j <- which(pick == k); if (!length(j)) next
    out$morb[, j] <- fits[[k]]$morb[, j, drop = FALSE]
    out$mort[, j] <- fits[[k]]$mort[, j, drop = FALSE]
  }
  out
}

# ---- Method 5: Bayesian hierarchical (INLA BYM2, EB Gamma-Poisson fallback) -
county_adjacency <- function(shp) {
  s2 <- sf::sf_use_s2(); suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(s2)))
  nb <- spdep::poly2nb(shp, queen = TRUE, snap = 0.01)
  A <- spdep::nb2mat(nb, style = "B", zero.policy = TRUE)
  A <- as(Matrix::Matrix(A, sparse = TRUE), "generalMatrix")
  A
}

# detection prior taken from the triangulated deterministic estimates
coverage_from_tri <- function(obs, tri_M, grid) {
  cy <- paste(grid$county, grid$year)
  tot <- rowsum(tri_M, cy, reorder = FALSE)
  o   <- rowsum(obs, cy, reorder = FALSE)[, 1]
  mu  <- rowMeans(tot)
  cov <- ifelse(mu > 0 & o > 0, pmin(pmax(o / mu, 0.005), 1), NA)
  cov[is.na(cov)] <- median(cov, na.rm = TRUE); if (!is.finite(cov[1])) cov[is.na(cov)] <- 0.5
  ratio <- tot / ifelse(mu > 0, mu, 1); ratio[mu <= 0, ] <- 1
  idx <- match(cy, rownames(tot))
  list(cover = cov[idx], ratio = ratio[idx, , drop = FALSE], idx = idx)
}

m5_one <- function(obs, grid, cov, adj, B, use_inla = TRUE) {
  n <- nrow(grid)
  if (sum(obs) == 0) return(list(M = matrix(0, n, B), engine = "none (no cases)"))
  off <- log(pmax(grid$pop, 1) * cov$cover)
  cty <- as.integer(factor(grid$county, levels = sort(unique(grid$county))))
  lam <- NULL; engine <- "INLA BYM2 (negative binomial)"
  if (use_inla && requireNamespace("INLA", quietly = TRUE)) {
    lam <- tryCatch({
      dat <- data.frame(y = obs, sex = grid$gender,
                        age = match(grid$age_group, AGE_LEVELS),
                        yr = as.integer(factor(grid$year)), cty = cty,
                        cy = as.integer(factor(paste(grid$county, grid$year))))
      f <- y ~ 1 + sex + f(age, model = "rw1", constr = TRUE) +
        f(yr, model = "iid") +
        f(cty, model = "bym2", graph = adj, scale.model = TRUE, constr = TRUE) +
        f(cy, model = "iid")
      fit <- INLA::inla(f, data = dat, family = "nbinomial", offset = off,
                        control.compute = list(config = TRUE),
                        control.predictor = list(compute = TRUE), num.threads = 2)
      sm <- INLA::inla.posterior.sample(B, fit, selection = list(Predictor = 1:n))
      P <- vapply(sm, function(s) as.numeric(s$latent[1:n]), numeric(n))
      exp(P - off)
    }, error = function(e) { message("INLA failed: ", conditionMessage(e)); NULL })
  }
  if (is.null(lam)) {
    engine <- "Empirical-Bayes Gamma-Poisson (INLA unavailable)"
    E <- pmax(grid$pop, 1) * cov$cover
    lam <- matrix(0, n, B)
    grp <- paste(grid$year, grid$gender, grid$age_group)
    for (g in unique(grp)) {
      i <- which(grp == g); y <- obs[i]; e <- E[i]
      m <- sum(y) / sum(e)
      if (m == 0) next
      v <- max(weighted.mean((y / e - m)^2, e) - m / mean(e), m^2 * 1e-3)
      beta <- m / v; alpha <- m * beta
      lam[i, ] <- matrix(rgamma(length(i) * B, alpha + y, beta + e), length(i), B)
    }
  }
  list(M = pmax(pmax(grid$pop, 1) * lam * cov$ratio, 0), engine = engine)
}

m5_method <- function(cnt, grid, tri, shp, B, use_inla = TRUE) {
  adj <- if (use_inla) tryCatch(county_adjacency(shp[match(sort(unique(grid$county)), shp$county), ]),
                                error = function(e) NULL) else NULL
  if (is.null(adj)) use_inla <- FALSE
  out <- list(); eng <- character()
  for (md in c("Morbidity", "Mortality")) {
    obs <- observed_vec(cnt, grid, md)
    cov <- coverage_from_tri(obs, if (md == "Morbidity") tri$morb else tri$mort, grid)
    r <- m5_one(obs, grid, cov, adj, B, use_inla)
    out[[md]] <- r$M; eng[md] <- r$engine
  }
  list(morb = out$Morbidity, mort = out$Mortality, engine = eng)
}

# ---- Additional data adjustments (KNBS deaths, KDHS prevalence, programme) --
grid_group <- function(grid, keys) do.call(paste, c(grid[keys], sep = "|"))

adjust_knbs <- function(M, grid, knbs, how = c("scale", "floor")) {
  how <- match.arg(how)
  keys <- intersect(c("county", "year", "gender", "age_group"), names(knbs))
  keys <- keys[vapply(keys, function(k) !all(is.na(knbs[[k]])), logical(1))]
  if (!length(keys) || !"deaths" %in% names(knbs)) return(M)
  k <- knbs |> group_by(across(all_of(keys))) |> summarise(deaths = sum(deaths, na.rm = TRUE), .groups = "drop")
  g <- grid_group(grid, keys); kg <- do.call(paste, c(k[keys], sep = "|"))
  tot <- rowsum(M, g, reorder = FALSE); mu <- rowMeans(tot)
  f <- k$deaths[match(rownames(tot), kg)] / mu
  f[!is.finite(f) | is.na(f)] <- 1
  if (how == "floor") f <- pmax(f, 1)
  M * f[match(g, rownames(tot))]
}

# rows of the grid a source row applies to (blank county / year = all)
src_mask <- function(grid, r) {
  (is.na(r$county %||% NA) | grid$county == r$county) & (is.na(r$year %||% NA) | grid$year == r$year)
}

# Prevalence-type sources (KDHS, APHRC, literature, surveys): precision-weighted
# log-scale update of the modelled prevalence, applied to the covered strata.
adjust_prev <- function(M, grid, src, dur = 1, default_cv = 0.25) {
  for (i in seq_len(nrow(src))) {
    r <- src[i, , drop = FALSE]; m <- which(src_mask(grid, r))
    if (!length(m) || is.na(r$prev) || r$prev <= 0) next
    pop <- sum(grid$pop[m]); cs <- colSums(M[m, , drop = FALSE]) * dur
    if (all(cs <= 0)) next
    lp <- log(pmax(cs / pop, 1e-12)); mu_m <- mean(lp); s2m <- max(var(lp), 1e-4)
    cv <- if (!is.null(r$se) && !is.na(r$se)) r$se / r$prev else default_cv
    s2k <- max(cv^2, 1e-4); s2p <- 1 / (1 / s2m + 1 / s2k)
    mup <- s2p * (mu_m / s2m + log(r$prev) / s2k)
    fac <- exp(mup + (lp - mu_m) * sqrt(s2p / s2m) - lp)
    M[m, ] <- sweep(M[m, , drop = FALSE], 2, fac, "*")
  }
  M
}

# Register / programme counts (NCPWD, social protection, programme): lower bound
floor_cases <- function(M, grid, src) {
  for (i in seq_len(nrow(src))) {
    r <- src[i, , drop = FALSE]; m <- which(src_mask(grid, r))
    if (!length(m) || is.na(r$cases)) next
    tot <- colSums(M[m, , drop = FALSE]); f <- ifelse(tot > 0, pmax(1, r$cases / tot), 1)
    M[m, ] <- sweep(M[m, , drop = FALSE], 2, f, "*")
  }
  M
}

# Literature under-ascertainment multipliers (estimate with 95% CI)
adjust_mult <- function(M, grid, src, B = ncol(M)) {
  for (i in seq_len(nrow(src))) {
    r <- src[i, , drop = FALSE]; m <- which(src_mask(grid, r))
    if (!length(m) || is.na(r$mult) || r$mult <= 0) next
    sd <- if (!is.null(r$mult_sd) && !is.na(r$mult_sd)) r$mult_sd else 0.1
    M[m, ] <- sweep(M[m, , drop = FALSE], 2, exp(rnorm(B, log(r$mult), sd)), "*")
  }
  M
}

# Health-service utilization (OPD attendance, admissions, ...): care-seeking adjustment.
# Utilization per capita is compared with a benchmark (upper quantile across counties);
# counties using services less than the benchmark have their cases scaled up (capped).
adjust_util <- function(M, grid, src, q = 0.75, cap = 3, sd = 0.10, B = ncol(M)) {
  src <- src[!is.na(src$util) & !is.na(src$county), , drop = FALSE]
  if (!nrow(src)) return(M)
  if (!"year" %in% names(src)) src$year <- NA_integer_
  pcap <- if (max(src$util, na.rm = TRUE) <= 20) src$util else {   # counts -> per capita
    pop <- grid |> dplyr::group_by(county, year) |> dplyr::summarise(pop = sum(pop), .groups = "drop")
    pm  <- match(paste(src$county, ifelse(is.na(src$year), max(grid$year), src$year)), paste(pop$county, pop$year))
    src$util / pop$pop[pm]
  }
  src$pc <- pcap; src <- src[is.finite(src$pc) & src$pc > 0, , drop = FALSE]
  if (!nrow(src)) return(M)
  bench <- quantile(src$pc, q, names = FALSE)
  for (i in seq_len(nrow(src))) {
    r <- src[i, , drop = FALSE]; m <- which(src_mask(grid, r)); if (!length(m)) next
    f <- min(max(bench / r$pc, 1), cap)
    if (f <= 1) next
    M[m, ] <- sweep(M[m, , drop = FALSE], 2, exp(rnorm(B, log(f), sd)), "*")
  }
  M
}

apply_adjustments <- function(res, grid, ad) {
  if (ad$knbs_how != "off") for (k in ad$knbs) res$mort <- adjust_knbs(res$mort, grid, k, ad$knbs_how)
  for (k in ad$mult) res$morb <- adjust_mult(res$morb, grid, k)
  if (isTRUE(ad$use_util)) for (k in ad$util) res$morb <- adjust_util(res$morb, grid, k, ad$util_q, ad$util_cap, ad$util_sd)
  if (isTRUE(ad$use_kdhs)) for (k in ad$kdhs) res$morb <- adjust_prev(res$morb, grid, k, ad$dur)
  if (isTRUE(ad$use_prog)) for (k in ad$prog) res$morb <- floor_cases(res$morb, grid, k)
  res
}

# ------------------------------------------------------------ metrics -------
beta_from_ci <- function(m, lo, hi, B) {
  m <- min(max(m, 1e-4), 0.9999)
  sd <- max((hi - lo) / 3.92, 1e-4)
  k <- max(m * (1 - m) / sd^2 - 1, 2)
  rbeta(B, m * k, (1 - m) * k)
}

paf_draws <- function(rf, B) {
  if (is.null(rf) || !nrow(rf)) return(NULL)
  rf <- rf[!is.na(rf$prevalence_pct) & !is.na(rf$RR), , drop = FALSE]
  if (!nrow(rf)) return(NULL)
  keep <- matrix(1, 1, B)
  for (i in seq_len(nrow(rf))) {
    p <- rf$prevalence_pct[i] / 100
    lo <- rf$RR_lo[i] %||% rf$RR[i]; hi <- rf$RR_hi[i] %||% rf$RR[i]
    sdl <- max((log(hi) - log(lo)) / 3.92, 1e-6)
    rr <- exp(rnorm(B, log(rf$RR[i]), sdl))
    paf <- p * (rr - 1) / (1 + p * (rr - 1))
    keep <- keep * (1 - pmax(paf, 0))
  }
  1 - as.numeric(keep)
}

# Life table from age-group life expectancies (e_x); returns person-years weights L
lifetable_L <- function(ex) {
  n <- c(diff(AGE_START), NA); k <- length(ex)
  s <- rep(NA_real_, k - 1)
  for (i in 1:(k - 1)) s[i] <- (ex[i] - n[i] / 2) / (n[i] / 2 + ex[i + 1])
  s <- pmin(pmax(s, 0.001), 0.9999)
  l <- c(1, cumprod(s))
  L <- numeric(k)
  L[1:(k - 1)] <- l[1:(k - 1)] * n[1:(k - 1)] * (1 + s) / 2
  L[k] <- l[k] * ex[k]
  L
}

hale_table <- function(prevM, grid, dw, B) {
  g <- paste(grid$county, grid$year, grid$gender, sep = "|")
  ug <- unique(g); out <- vector("list", length(ug)); Hm <- matrix(NA_real_, length(ug), B)
  Lm <- numeric(length(ug)); Pw <- numeric(length(ug)); meta <- vector("list", length(ug))
  for (j in seq_along(ug)) {
    i <- which(g == ug[j]); i <- i[order(match(grid$age_group[i], AGE_LEVELS))]
    if (length(i) != length(AGE_LEVELS) || anyNA(grid$le[i])) next
    L <- lifetable_L(grid$le[i])
    b <- pmin(sweep(prevM[i, , drop = FALSE] / pmax(grid$pop[i], 1), 2, dw, "*"), 1)
    Hm[j, ] <- grid$le[i][1] * colSums(L * (1 - b)) / sum(L)
    Lm[j] <- grid$le[i][1]; Pw[j] <- sum(grid$pop[i])
    meta[[j]] <- data.frame(county = grid$county[i][1], year = grid$year[i][1], gender = grid$gender[i][1])
  }
  ok <- !is.na(Hm[, 1]); if (!any(ok)) return(NULL)
  meta <- do.call(rbind, meta[ok]); Hm <- Hm[ok, , drop = FALSE]; Lm <- Lm[ok]; Pw <- Pw[ok]
  cs <- cbind(meta, LE = Lm, w = Pw)
  fmt <- function(H, LE, keys) {
    s <- sum_draws(H); l <- sum_draws(LE - H)
    rbind(cbind(keys, metric = "HALE", s), cbind(keys, metric = "HALE_lost", l))
  }
  ct <- fmt(Hm, matrix(Lm, nrow(Hm), B), meta)
  ky <- paste(cs$year, cs$gender); uk <- unique(ky)
  nat <- lapply(uk, function(k) {
    i <- which(ky == k); w <- cs$w[i] / sum(cs$w[i])
    H <- colSums(Hm[i, , drop = FALSE] * w); le <- sum(cs$LE[i] * w)
    fmt(matrix(H, 1), matrix(le, 1, B), data.frame(county = "Kenya", year = cs$year[i][1], gender = cs$gender[i][1]))
  })
  rbind(ct, do.call(rbind, nat))
}

RATE_OF <- c(morb = "incidence_rate", prev = "prevalence_rate", mort = "mortality_rate",
             yll = "yll_rate", yld = "yld_rate", daly = "daly_rate", qaly = "qaly_rate")

metric_mats <- function(res, grid, par, B) {
  dw <- beta_from_ci(par$dw, par$dw_lo, par$dw_hi, B)
  le <- grid$le; le[is.na(le)] <- 0
  ann <- ifelse(par$disc > 0, (1 - exp(-par$disc * le)) / par$disc, le)
  prev <- res$morb * par$dur
  yll  <- res$mort * le
  yld  <- sweep(prev, 2, dw, "*")
  qaly <- prev * max(par$u0 - par$uc, 0) + res$mort * par$u0 * ann
  paf  <- paf_draws(par$rf, B)
  mats <- list(morb = res$morb, prev = prev, mort = res$mort, yll = yll, yld = yld,
               daly = yll + yld, qaly = qaly)
  if (!is.null(paf)) {
    mats$paf_cases  <- sweep(res$morb, 2, paf, "*")
    mats$paf_deaths <- sweep(res$mort, 2, paf, "*")
    mats$paf_daly   <- sweep(yll + yld, 2, paf, "*")
  }
  list(mats = mats, dw = dw, paf = paf)
}

# Long summary of all metrics for one grouping of the grid
level_summary <- function(mats, obs, grid, by, B) {
  g <- grid_group(grid, by)
  ny <- length(unique(grid$year)); div <- if ("year" %in% by) 1 else ny
  pop <- rowsum(grid$pop, g, reorder = FALSE)[, 1] / div
  keys <- rownames(rowsum(grid$pop, g, reorder = FALSE))
  kd <- as.data.frame(do.call(rbind, strsplit(keys, "|", fixed = TRUE)), stringsAsFactors = FALSE)
  names(kd) <- by
  if ("year" %in% by) kd$year <- as.integer(kd$year)
  rows <- list()
  for (m in names(mats)) {
    R <- rowsum(mats[[m]], g, reorder = FALSE) / div
    rows[[m]] <- cbind(kd, metric = m, sum_draws(R))
    if (m %in% names(RATE_OF))
      rows[[paste0(m, "_r")]] <- cbind(kd, metric = RATE_OF[[m]], sum_draws(R / pop * 1e5))
  }
  for (m in names(obs)) {
    v <- rowsum(obs[[m]], g, reorder = FALSE)[, 1] / div
    rows[[paste0("o", m)]] <- cbind(kd, metric = paste0("observed_", m), est = v, lo = v, hi = v)
  }
  out <- do.call(rbind, rows); rownames(out) <- NULL
  out
}

compute_results <- function(res, cnt, grid, par, B) {
  mm <- metric_mats(res, grid, par, B)
  obs <- list(morb = observed_vec(cnt, grid, "Morbidity"), mort = observed_vec(cnt, grid, "Mortality"))
  nat <- grid; nat$county <- "Kenya"
  L <- list(
    cy = level_summary(mm$mats, obs, grid, c("county", "year"), B),
    c  = level_summary(mm$mats, obs, grid, "county", B),
    y  = level_summary(mm$mats, obs, grid, "year", B),
    as = level_summary(mm$mats, obs, grid, c("gender", "age_group"), B),
    csy = level_summary(mm$mats, obs, grid, c("county", "year", "gender"), B))
  L$hale <- hale_table(mm$mats$prev, grid, mm$dw, B)
  if (!is.null(mm$paf)) {
    q <- quantile(mm$paf, c(0.5, 0.025, 0.975), names = FALSE)
    L$paf <- data.frame(metric = "PAF (combined)", est = mean(mm$paf), lo = q[2], hi = q[3])
  }
  L
}

# ------------------------------------------------------- full pipeline ------
run_all <- function(cnt, grid, W, agg = NULL, shp, ad = list(), par, B = 300,
                    sd_w = 0.10, use_inla = TRUE, seed = 2026, progress = function(m, v) NULL) {
  set.seed(seed)
  fits <- list(); step <- 0; total <- 8
  tick <- function(msg) { step <<- step + 1; progress(msg, step / total) }
  if (!is.null(agg) && nrow(agg)) {
    tick("Method 0: capture-recapture with KHIS aggregate")
    fits$M0 <- m0_method(cnt, grid, agg, B)
  } else step <- step + 1
  for (m in c("M1", "M2", "M3", "M4")) {
    tick(paste("Deterministic weighting", m))
    fits[[m]] <- weight_method(cnt, grid, W, m, B, sd_w)
  }
  det <- fits[names(fits) %in% paste0("M", 0:4)]
  tick("Triangulating M0-M4")
  fits$TRI <- triangulate(det, B)
  tick("Method 5: Bayesian hierarchical model")
  fits$M5 <- m5_method(cnt, grid, fits$TRI, shp, B, use_inla)
  out <- list(); engine <- fits$M5$engine
  tick("Adjusting with KNBS / KDHS / programme data and computing metrics")
  for (m in names(fits)) {
    r <- apply_adjustments(fits[[m]], grid, ad)
    out[[m]] <- compute_results(r, cnt, grid, par, B)
  }
  progress("Done", 1)
  attr(out, "engine") <- engine
  attr(out, "cr") <- fits$M0$cr
  out
}

# ------------------------------------------- input normalisers (uploads) -----
first_col <- function(nm, pats) {
  for (p in pats) { h <- nm[grepl(p, nm)]; if (length(h)) return(h[1]) }
  NA_character_
}

# KHIS aggregate: long (county/year/cases) or wide (one column per year)
norm_agg <- function(raw, tracker = NULL) {
  x <- janitor::clean_names(as.data.frame(raw)); nm <- names(x)
  ycols <- nm[grepl("(^|_)(20[12][0-9])$", nm)]
  if (!"year" %in% nm && !"periodid" %in% nm && !"period_id" %in% nm && length(ycols)) {
    id <- setdiff(nm, ycols)
    x <- tidyr::pivot_longer(x, all_of(ycols), names_to = "yr_col", values_to = "cases")
    x$year <- as.integer(sub(".*(20[12][0-9])$", "\\1", x$yr_col))
    x$condition_raw <- trimws(gsub("_", " ", sub("_?(20[12][0-9])$", "", x$yr_col)))
    nm <- names(x)
  }
  ycol <- first_col(nm, c("^year$", "^periodid$", "^period_id$", "^periodname$"))
  ccol <- first_col(nm, c("^county$", "orgunitlevel2", "org_unit_level2", "^orgunitlevel_2$"))
  vcol <- first_col(nm, c("^cases$", "^value$", "^total", "cases", "count"))
  fcol <- first_col(nm, c("^facility_code$", "^organisationunitcode$", "^organisation_unit_code$", "^organisationunitcode"))
  rcol <- first_col(nm, c("reporting_rate", "^rate$", "reporing_rate"))
  if (is.na(ycol) || is.na(vcol)) stop("Could not find year and case-count columns in the aggregate file.")
  out <- data.frame(year = suppressWarnings(as.integer(x[[ycol]])),
                    cases = suppressWarnings(as.numeric(x[[vcol]])), stringsAsFactors = FALSE)
  if (!is.na(ccol)) out$county <- as.character(x[[ccol]])
  dcol <- first_col(nm, c("^condition_raw$", "^condition$", "^disease$", "^cause$", "^indicator$"))
  if (!is.na(dcol)) out$condition <- as.character(x[[dcol]])
  if (!is.na(fcol)) out$facility_code <- as.character(x[[fcol]])
  if (!is.na(rcol)) out$rate <- suppressWarnings(as.numeric(x[[rcol]]))
  if (!"county" %in% names(out) && "facility_code" %in% names(out) && !is.null(tracker)) {
    map <- tracker[!duplicated(tracker$facility_code), c("facility_code", "county")]
    out$county <- map$county[match(out$facility_code, map$facility_code)]
  }
  if (!"county" %in% names(out)) stop("Aggregate file needs a county column (or facility codes matching the tracker).")
  out[!is.na(out$year) & !is.na(out$cases), ]
}

norm_extra <- function(raw, kind, county_ref) {
  x <- janitor::clean_names(as.data.frame(raw)); nm <- names(x)
  out <- data.frame(row.names = seq_len(nrow(x)))
  cc <- first_col(nm, c("^county$", "county", "orgunitlevel2", "org_unit_level2", "region", "location", "area"))
  yc <- first_col(nm, c("^year$", "year", "^periodid$", "^periodname$"))
  sc <- first_col(nm, c("^gender$", "^sex$"))
  ac <- first_col(nm, c("^age_group$", "^age$", "age"))
  if (!is.na(cc)) {
    cty <- harmonise_county(x[[cc]], county_ref)
    out$county <- cty
  }
  if (!is.na(yc)) out$year <- suppressWarnings(as.integer(x[[yc]]))
  if (kind == "knbs") {
    dc <- first_col(nm, c("^deaths$", "death", "^number$", "^value$"))
    if (is.na(dc)) stop("KNBS file needs a 'deaths' column.")
    out$deaths <- suppressWarnings(as.numeric(x[[dc]]))
    if (!is.na(sc)) { g <- std_sex(x[[sc]]); if (!all(is.na(g))) out$gender <- g }
    if (!is.na(ac)) { a <- std_age(x[[ac]]); if (any(a %in% AGE_LEVELS)) out$age_group <- a }
    ec <- first_col(nm, c("cause", "condition", "disease", "icd"))
    if (!is.na(ec)) out$cause <- as.character(x[[ec]])
  } else if (kind == "kdhs") {
    pc <- first_col(nm, c("^prevalence", "prev", "^value$", "percent", "estimate"))
    if (is.na(pc)) stop("KDHS file needs a prevalence column.")
    p <- suppressWarnings(as.numeric(x[[pc]])); if (max(p, na.rm = TRUE) > 1) p <- p / 100
    out$prev <- p
    sec <- first_col(nm, c("^se$", "std_err", "standard_error"))
    lo <- first_col(nm, c("lower", "^lo$", "ci_low")); hi <- first_col(nm, c("upper", "^hi$", "ci_up"))
    sc2 <- if (!is.na(sec)) as.numeric(x[[sec]]) else NA_real_
    if (all(is.na(sc2)) && !is.na(lo) && !is.na(hi)) {
      l <- as.numeric(x[[lo]]); h <- as.numeric(x[[hi]])
      if (max(h, na.rm = TRUE) > 1) { l <- l / 100; h <- h / 100 }
      sc2 <- (h - l) / 3.92
    } else if (!all(is.na(sc2)) && max(as.numeric(x[[pc]]), na.rm = TRUE) > 1) sc2 <- sc2 / 100
    out$se <- sc2
    ic <- first_col(nm, c("indicator", "condition", "disease"))
    if (!is.na(ic)) out$indicator <- as.character(x[[ic]])
  } else if (kind == "util") {
    uc <- first_col(nm, c("^utili[sz]ation", "workload", "attendance", "visits", "admission", "bed_days", "^value$", "^number$", "^count"))
    if (is.na(uc)) stop("Utilization file needs a column such as utilization / visits / attendance / admissions.")
    out$util <- suppressWarnings(as.numeric(x[[uc]]))
  } else if (kind == "mult") {
    mc <- first_col(nm, c("^multiplier", "^factor", "^estimate$", "^value$"))
    if (is.na(mc)) stop("Multiplier file needs a 'multiplier' column.")
    out$mult <- suppressWarnings(as.numeric(x[[mc]]))
    lo <- first_col(nm, c("lower", "^lo$")); hi <- first_col(nm, c("upper", "^hi$"))
    out$mult_sd <- if (!is.na(lo) && !is.na(hi)) (log(as.numeric(x[[hi]])) - log(as.numeric(x[[lo]]))) / 3.92 else NA_real_
  } else {
    vc <- first_col(nm, c("^cases$", "patients", "^value$", "number", "count", "total"))
    if (is.na(vc)) stop("Programme file needs a cases/patients column.")
    out$cases <- suppressWarnings(as.numeric(x[[vc]]))
  }
  out
}

RF_TEMPLATE <- data.frame(risk_factor = c("Example risk factor 1", "Example risk factor 2"),
                          prevalence_pct = c(NA_real_, NA_real_), RR = c(NA_real_, NA_real_),
                          RR_lo = c(NA_real_, NA_real_), RR_hi = c(NA_real_, NA_real_))

METRIC_LAB <- c(
  observed_morb = "Observed cases (morbidity)", morb = "Adjusted cases (morbidity)",
  observed_mort = "Observed deaths (mortality)", mort = "Adjusted deaths (mortality)",
  incidence_rate = "Incidence per 100,000", prev = "Prevalent cases",
  prevalence_rate = "Prevalence per 100,000", mortality_rate = "Mortality per 100,000",
  yll = "YLL", yld = "YLD", daly = "DALYs", daly_rate = "DALYs per 100,000",
  yll_rate = "YLL per 100,000", yld_rate = "YLD per 100,000",
  qaly = "QALYs lost", qaly_rate = "QALYs lost per 100,000",
  paf_cases = "PAF-attributable cases", paf_deaths = "PAF-attributable deaths",
  paf_daly = "PAF-attributable DALYs", HALE = "HALE (years)", HALE_lost = "HALE lost (years)")
mlab <- function(x) { l <- METRIC_LAB[as.character(x)]; ifelse(is.na(l), as.character(x), l) }


# ------------------------------------------------------ disease ranking -----
# National ranking of diseases (deterministic weighting M1-M4 + triangulated).
# One disability weight (par$dw) is applied to every disease: DALY ranks are
# therefore driven mainly by YLL and case counts unless weights are refined.
rank_diseases <- function(d, grid, W, by = "level3", year = NULL, top_n = 40, B = 200,
                          sd_w = 0.10, par, seed = 2026, shp = NULL, bayes = FALSE,
                          use_inla = FALSE, progress = function(m, v) NULL) {
  set.seed(seed)
  if (!is.null(year)) d <- d[d$year == year, ]
  d$disease <- if (by == "icd3") substr(d$final_code, 1, 3) else if (by == "final_code") d$final_code else d[[by]]
  d <- d[!is.na(d$disease) & nzchar(d$disease), ]
  tab <- d |> dplyr::group_by(disease, county, year, gender, age_group, level = keph_level_code, mode) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |> as.data.frame()
  top <- names(sort(tapply(tab$n, tab$disease, sum), decreasing = TRUE))[seq_len(min(top_n, length(unique(tab$disease))))]
  tab <- tab[tab$disease %in% top, ]
  dis <- sort(unique(tab$disease)); nd <- length(dis)
  le <- grid$le[match(paste(tab$county, tab$year, tab$gender, tab$age_group, sep = "|"), grid$sid)]
  le[is.na(le)] <- 0
  dw <- beta_from_ci(par$dw, par$dw_lo, par$dw_hi, B)
  ny <- if (is.null(year)) length(unique(d$year)) else 1
  agg <- function(D, i) {                       # disease x B matrix
    M <- matrix(0, nd, B)
    if (length(i)) { R <- rowsum(D, tab$disease[i], reorder = FALSE); M[match(rownames(R), dis), ] <- R }
    M / ny
  }
  fits <- list()
  for (m in c("M1", "M2", "M3", "M4")) {
    w <- prep_weights(W, m); kw <- match(paste(tab$county, tab$level), paste(w$county, w$level))
    lw <- qlogis(pmin(pmax(w$w, 1e-4), 1 - 1e-4))
    Wm <- plogis(lw + sd_w * matrix(rnorm(nrow(w) * B), nrow(w), B)); Wm[w$w >= 0.999, ] <- 1
    ok <- which(!is.na(kw))
    D <- matrix(0, nrow(tab), B)
    D[ok, ] <- matrix(rpois(length(ok) * B, rep(tab$n[ok], B)), length(ok), B) / Wm[kw[ok], , drop = FALSE]
    im <- which(tab$mode == "Morbidity"); id <- which(tab$mode == "Mortality")
    cases <- agg(D[im, , drop = FALSE], im); deaths <- agg(D[id, , drop = FALSE], id)
    yll <- agg(D[id, , drop = FALSE] * le[id], id)
    yld <- sweep(cases * par$dur, 2, dw, "*")
    fits[[m]] <- list(cases = cases, deaths = deaths, yll = yll, yld = yld, daly = yll + yld)
    rm(D)
  }
  pick <- sample(seq_along(fits), B, replace = TRUE); tri <- fits[[1]]
  for (k in seq_along(fits)) { j <- which(pick == k)
    for (nm in names(tri)) tri[[nm]][, j] <- fits[[k]][[nm]][, j, drop = FALSE] }
  fits$TRI <- tri
  if (bayes && !is.null(shp)) {                 # Method 5 per disease (full grid, prior from M1-M4)
    g <- if (is.null(year)) grid[grid$year %in% unique(d$year), ] else grid[grid$year == year, ]
    f5 <- list(cases = matrix(0, nd, B), deaths = matrix(0, nd, B), yll = matrix(0, nd, B))
    leg <- ifelse(is.na(g$le), 0, g$le)
    for (i in seq_len(nd)) {
      progress(paste("Bayesian model:", dis[i]), i / nd)
      cn <- tab[tab$disease == dis[i], ]
      dets <- lapply(c("M1", "M2", "M3", "M4"), function(m) weight_method(cn, g, W, m, B, sd_w))
      t5 <- triangulate(setNames(dets, c("M1", "M2", "M3", "M4")), B)
      r5 <- tryCatch(m5_method(cn, g, t5, shp, B, use_inla), error = function(e) NULL)
      if (is.null(r5)) next
      f5$cases[i, ] <- colSums(r5$morb) / ny; f5$deaths[i, ] <- colSums(r5$mort) / ny
      f5$yll[i, ] <- colSums(r5$mort * leg) / ny
    }
    f5$yld <- sweep(f5$cases * par$dur, 2, dw, "*"); f5$daly <- f5$yll + f5$yld
    fits$M5 <- f5
  }
  ocase <- tapply(tab$n[tab$mode == "Morbidity"], tab$disease[tab$mode == "Morbidity"], sum)
  odeath <- tapply(tab$n[tab$mode == "Mortality"], tab$disease[tab$mode == "Mortality"], sum)
  lapply(fits, function(f) {
    dplyr::bind_rows(lapply(names(f), function(mt) {
      M <- f[[mt]]; s <- sum_draws(M)
      rk <- apply(M, 2, function(x) rank(-x, ties.method = "min"))
      rq <- matrix(matrixStats::rowQuantiles(rk, probs = c(0.025, 0.975), drop = FALSE), nrow = nd)
      data.frame(disease = dis, metric = mt, s, rank = rank(-s$est, ties.method = "min"),
                 rank_lo = rq[, 1], rank_hi = rq[, 2],
                 observed_cases = as.numeric(ocase[dis]) / ny, observed_deaths = as.numeric(odeath[dis]) / ny)
    }))
  })
}

RANK_LAB <- c(cases = "Adjusted cases", deaths = "Adjusted deaths", yll = "YLL", yld = "YLD", daly = "DALYs")

# ==================================================================== UI =====
help_txt <- function(...) tags$p(class = "text-muted small", ...)

ui <- page_navbar(
  title = "Living Burden of Disease of Kenya",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1b6ca8"),
  id = "nav", fillable = FALSE,

  # ---- 1 Data ---------------------------------------------------------------
  nav_panel("1. Data",
    layout_columns(col_widths = c(6, 6),
      card(card_header("Aggregate data availability"),
        radioButtons("agg_avail", "Is KHIS aggregate data available?",
                     c("Yes - I will upload it" = "yes", "No - use tracker data only" = "no"),
                     selected = "no"),
        help_txt("Method 0 (capture-recapture with the aggregate) is only run when aggregate data is supplied."),
        conditionalPanel("input.agg_avail == 'yes'",
          fileInput("agg_file", "KHIS aggregate file (csv / xlsx / rds)"),
          help_txt("Long (county, year, cases[, facility code, reporting rate]) or wide KHIS export with one column per year."),
          uiOutput("agg_status"))),
      card(card_header("Individual-level tracker data (df_dfs)"),
        radioButtons("trk_src", "Source",
                     c("Upload file" = "upload", "Project cache (Cache/dfs_df_clean.rds or khis_tracker.rds)" = "cache",
                       "Object in my R session (df_dfs / dfs_df)" = "session"), selected = "upload"),
        conditionalPanel("input.trk_src == 'upload'", fileInput("trk_file", "Tracker file (csv / xlsx / rds)")),
        selectizeInput("years", "Years to keep", choices = 2017:2026, selected = 2022:2025, multiple = TRUE),
        actionButton("load_clean", "Load and clean data", class = "btn-primary", icon = icon("broom")),
        uiOutput("trk_status"))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Cleaning report"), DTOutput("clean_tbl"),
           downloadButton("dl_clean", "Download cleaned data (csv)", class = "btn-sm mt-2")),
      card(card_header("Reference data"), uiOutput("ref_status"),
        fileInput("pop_file", "Override: population + life expectancy (csv/xlsx)"),
        fileInput("w_file", "Override: facility weights (csv/xlsx)"),
        help_txt("Weights need county, KEPH level, weights_by_facility, weights by_level_4_6, weght_by_bedcapacity, weight_by_catchment_pop.")))),

  # ---- 2 Additional data ----------------------------------------------------
  nav_panel("2. Additional data",
    layout_columns(col_widths = c(4, 4, 4),
      card(card_header("KNBS vital statistics (mortality)"),
        fileInput("knbs_file", "KNBS deaths (csv/xlsx)"),
        help_txt("Columns: deaths; optional county, year, gender, age_group, cause."),
        textInput("knbs_cause", "Cause filter (regex, blank = file already condition-specific)", ""),
        radioButtons("knbs_how", "Adjust modelled deaths",
                     c("Calibrate to KNBS totals" = "scale", "KNBS as lower bound" = "floor", "Off" = "off"))),
      card(card_header("KDHS prevalence / distribution"),
        fileInput("kdhs_file", "KDHS prevalence (csv/xlsx)"),
        help_txt("Columns: county, prevalence (% or proportion); optional year, se or lower/upper."),
        uiOutput("kdhs_ind_ui"),
        checkboxInput("use_kdhs", "Combine county prevalence with KDHS (Bayesian update)", TRUE)),
      card(card_header("Programme data"),
        fileInput("prog_file", "Programme data (csv/xlsx)"),
        help_txt("Columns: county, year, cases (e.g. patients on treatment)."),
        checkboxInput("use_prog", "Use as lower bound for adjusted cases", TRUE))),
    card(card_header("More sources: social protection, NCPWD, APHRC reports, other surveys"),
      layout_columns(col_widths = c(3, 3, 3, 3),
        textInput("src_name", "Source name", placeholder = "e.g. NCPWD register 2024"),
        selectInput("src_type", "Source type", c("Social protection register", "NCPWD disability register",
          "APHRC report / survey", "Literature review", "Programme data", "Other")),
        selectInput("src_role", "Use for adjusting",
          c("Case lower bound (register / beneficiary counts)" = "lower",
            "Prevalence estimate (survey / report)" = "prev",
            "Under-ascertainment multiplier" = "mult",
            "Health service utilization (care-seeking adjustment)" = "util",
            "Mortality totals" = "deaths")),
        fileInput("src_file", "File (csv / xlsx)")),
      help_txt("Lower bound: county, year, cases.  Prevalence: county, year, prevalence (% or proportion), se or lower/upper.  Multiplier: county, year, multiplier, lower, upper.  Utilization: county, year, visits/attendance/admissions (counts or per capita).  Mortality: deaths, optional county/year/gender/age_group. Blank county = national; blank year = all years."),
      layout_columns(col_widths = c(3, 3, 3, 3),
        checkboxInput("use_util", "Adjust cases for utilization (care-seeking)", TRUE),
        sliderInput("util_q", "Benchmark: utilization percentile", 0.5, 1, 0.75, 0.05),
        sliderInput("util_cap", "Maximum scale-up factor", 1, 10, 3, 0.5),
        sliderInput("util_sd", "Uncertainty of factor (log SD)", 0, 0.5, 0.10, 0.01)),
      actionButton("src_add", "Add source", icon = icon("plus"), class = "btn-primary btn-sm"),
      DTOutput("src_tbl"),
      layout_columns(col_widths = c(4, 8), selectInput("src_rm", "Remove source", choices = NULL),
                     actionButton("src_rm_btn", "Remove", class = "btn-outline-danger btn-sm mt-4"))),
    card(card_header("Literature review estimates (enter manually)"),
      help_txt("One row per study. Type: prevalence_pct (estimate and CI in %) or multiplier (e.g. 1.8 = true cases are 1.8 x reported). Blank county = national."),
      DTOutput("lit_tbl"), actionButton("lit_add", "Add row", icon = icon("plus"), class = "btn-sm mt-2"))),

  # ---- 3 Condition & parameters ----------------------------------------------
  nav_panel("3. Condition & parameters",
    card(card_header("Condition definition"),
      layout_columns(col_widths = c(4, 4, 4),
        div(
          radioButtons("cond_type", "Define condition by",
                       c("ICD-11 final_code" = "code", "Disease hierarchy level (GBD 1-6)" = "level",
                         "Code prefix (3-character groups / typed)" = "prefix")),
          conditionalPanel("input.cond_type == 'code'",
            checkboxInput("code_prefix", "Include all sub-codes (prefix match, e.g. 5a1 covers 5a10, 5a11 ...)", TRUE)),
          conditionalPanel("input.cond_type == 'level'",
            selectInput("cond_col", "GBD/ICD-11 hierarchy level", setNames(paste0("level", 1:6), paste("Level", 1:6)), "level4")),
          conditionalPanel("input.cond_type == 'prefix'",
            layout_columns(col_widths = c(8, 4), textInput("prefix_typed", "Add typed prefix(es), comma separated", ""),
                           actionButton("prefix_add", "Add", class = "btn-outline-primary btn-sm mt-4"))),
          checkboxInput("cond_split", "Estimate each selected condition separately (batch)", TRUE),
          help_txt("Untick to pool all selected conditions into one."),
          textInput("cond_label", "Label (used when pooled)", "Selected condition")),
        div(tags$h6("1. Tick the conditions to include"),
          textInput("cand_search", NULL, placeholder = "Search code or description"),
          layout_columns(col_widths = c(4, 4, 4),
            actionButton("cand_all", "Tick all shown", class = "btn-outline-secondary btn-sm"),
            actionButton("cand_none", "Untick all shown", class = "btn-outline-secondary btn-sm"),
            div(class = "d-flex gap-1", numericInput("cand_topn", NULL, 10, 1, 500, width = "70px"),
                actionButton("cand_top", "Tick top N", class = "btn-outline-primary btn-sm"))),
          div(style = "max-height:340px; overflow-y:auto; border:1px solid #ddd; padding:6px; border-radius:4px;",
              uiOutput("cand_ui")),
          help_txt("Shows the 200 most frequent matches; use search to narrow. Ticks are kept while you search.")),
        div(tags$h6(textOutput("sel_title", inline = TRUE)),
          div(style = "max-height:340px; overflow-y:auto; border:1px solid #ddd; padding:6px; border-radius:4px;",
              uiOutput("sel_ui")),
          layout_columns(col_widths = c(6, 6),
            actionButton("sel_delete", "Delete ticked", icon = icon("trash"), class = "btn-outline-danger btn-sm mt-2"),
            actionButton("sel_clear", "Clear all", class = "btn-outline-secondary btn-sm mt-2"))))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Burden parameters"),
        numericInput("dw", "Disability weight (mean)", 0.15, 0, 1, 0.01),
        layout_columns(numericInput("dw_lo", "DW lower", 0.10, 0, 1, 0.01),
                       numericInput("dw_hi", "DW upper", 0.20, 0, 1, 0.01)),
        numericInput("dur", "Average duration (years): prevalence = incidence x duration", 1, 0.01, 100, 0.1),
        numericInput("u0", "Population utility (no condition)", 0.85, 0, 1, 0.01),
        numericInput("uc", "Utility with condition", 0.70, 0, 1, 0.01),
        numericInput("disc", "Discount rate for QALYs", 0.03, 0, 0.2, 0.01)),
      card(card_header("Computation"),
        sliderInput("B", "Uncertainty draws", 100, 2000, 300, 100),
        sliderInput("sd_w", "Uncertainty of facility weights (logit SD)", 0, 0.5, 0.10, 0.01),
        numericInput("seed", "Random seed", 2026),
        checkboxInput("use_inla", "Use INLA for Method 5 (else empirical-Bayes)", TRUE))),
    card(card_header("Risk factors for population attributable fraction (Levin)"),
         help_txt("Double-click to edit. Prevalence of exposure in %, relative risk with 95% CI."),
         DTOutput("rf_tbl"))),

  # ---- 4 Method -------------------------------------------------------------
  nav_panel("4. Method",
    card(card_header("Estimation approach"),
      radioButtons("family", NULL,
        c("Deterministic (capture-recapture / weighting)" = "det", "Bayesian hierarchical model" = "bayes")),
      conditionalPanel("input.family == 'det'",
        radioButtons("det_method", "Select one deterministic method", choices = METHODS[c("M1","M2","M3","M4")]),
        help_txt("All methods are computed and can be switched on the Results and Compare pages.")),
      conditionalPanel("input.family == 'bayes'",
        help_txt("Method 5 uses the triangulated deterministic estimates as a prior on facility detection, then a spatial (BYM2) negative-binomial model with age, sex, year and county effects.")),
      actionButton("run", "Run all estimations", class = "btn-success btn-lg", icon = icon("play")),
      uiOutput("run_status"))),

  # ---- 5 Results ------------------------------------------------------------
  nav_panel("5. Results",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("res_cond", "Condition", choices = NULL),
        selectInput("res_method", "Method shown", choices = setNames(names(METHODS), METHODS), "TRI"),
        selectInput("res_year", "Year", "All"),
        selectInput("map_metric", "Map / plot metric", choices = setNames(names(METRIC_LAB), METRIC_LAB), "daly"),
        radioButtons("map_stat", "Map statistic", c("Estimate" = "est", "Lower 95%" = "lo", "Upper 95%" = "hi")),
        downloadButton("dl_xlsx", "Download all results (xlsx)")),
      uiOutput("kpis"),
      navset_card_tab(
        nav_panel("By condition", plotlyOutput("cond_bar", height = 420), DTOutput("cond_tbl")),
        nav_panel("Map", leafletOutput("map", height = 520), plotOutput("map3", height = 380)),
        nav_panel("Trend", plotlyOutput("trend", height = 420)),
        nav_panel("Counties", plotlyOutput("cty_bar", height = 700)),
        nav_panel("Age & sex", plotlyOutput("agesex", height = 450)),
        nav_panel("HALE & PAF", plotlyOutput("hale_plot", height = 380), DTOutput("paf_tbl")),
        nav_panel("Tables", selectInput("tbl_level", "Table",
          c("County x year" = "cy", "County (average annual)" = "c", "National by year" = "y",
            "Age x sex" = "as", "County x year x sex" = "csy", "HALE" = "hale")),
          DTOutput("res_tbl")))
    )),

  # ---- Disease ranking --------------------------------------------------------
  nav_panel("Disease ranking",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("rk_by", "Disease level", c("Level 2" = "level2", "Level 3" = "level3", "Level 4" = "level4",
                                                "Level 5" = "level5", "Level 6" = "level6", "ICD-11 3-character" = "icd3", "ICD-11 final_code" = "final_code"), "final_code"),
        selectInput("rk_year", "Year", "All"),
        numericInput("rk_top", "Diseases to rank (top by records)", 40, 5, 200, 5),
        selectInput("rk_method", "Method", c("Triangulated (M1-M4)" = "TRI", "M1" = "M1", "M2" = "M2", "M3" = "M3", "M4" = "M4",
                                             "M5 Bayesian hierarchical" = "M5")),
        checkboxInput("rk_bayes", "Also run Method 5 (Bayesian) for each disease - slower", FALSE),
        checkboxInput("rk_inla", "Use INLA for Method 5 (much slower)", FALSE),
        selectInput("rk_metric", "Rank by", setNames(names(RANK_LAB), RANK_LAB), "daly"),
        actionButton("rk_run", "Rank diseases", class = "btn-success", icon = icon("ranking-star")),
        help_txt("Uses the disability weight and duration from step 3 for every disease, so DALY ranks are driven mostly by YLL and case counts. Method 0 needs a condition-specific KHIS aggregate, so it is only run in the single-condition/batch results.")),
      navset_card_tab(
        nav_panel("Ranking chart", plotlyOutput("rk_plot", height = 750)),
        nav_panel("Table", DTOutput("rk_tbl")))
    )),

  # ---- 6 Compare ------------------------------------------------------------
  nav_panel("6. Compare methods",
    card(card_header("National estimates with 95% uncertainty interval, all methods"),
      layout_columns(col_widths = c(6, 6),
        selectInput("cmp_metric", "Metric", choices = setNames(names(METRIC_LAB), METRIC_LAB), "morb"),
        selectInput("cmp_year", "Year", "All")),
      plotlyOutput("cmp_plot", height = 450), DTOutput("cmp_tbl"))),

  # ---- About ----------------------------------------------------------------
  nav_panel("Methods & assumptions",
    card(tags$div(class = "p-3",
      tags$h4("Cleaning"), tags$p("df_dfs pipeline: names cleaned, years filtered, ages grouped (0-1, 1-4, 5-9, ..., 80+), sex/reporting mode/county harmonised to the county shapefile, KEPH level 2-6 coded; rows with unknown sex, age, county or level are dropped and reported."),
      tags$h4("Deterministic methods"),
      tags$ul(
        tags$li("M0: Chapman capture-recapture between tracker and KHIS aggregate (overlap counted per facility when codes exist, otherwise minimum of the two lists); aggregate is inflated by its reporting rate when given. The total is distributed to age/sex by tracker proportions; deaths are scaled by the same factor (assumption)."),
        tags$li("M1: observed / reporting-rate weight of each county-KEPH level (levels 2-6)."),
        tags$li("M2: levels 4-6 only, divided by the county level 4-6 weight."),
        tags$li("M3: divided by the county bed-capacity weight (tracker beds / KMHFR beds)."),
        tags$li("M4: divided by the county-level catchment-population weight."),
        tags$li("Uncertainty: Poisson counts and logit-normal weights, Monte Carlo draws. Weights above 1 are capped at 1; missing weights take the median.")),
      tags$h4("Triangulation"), tags$p("Equal-weight mixture of the M0-M4 draws: between-method spread is added to within-method uncertainty."),
      tags$h4("Method 5 (Bayesian)"), tags$p("Observed counts ~ negative binomial with offset log(population x detection). Detection comes from the triangulated estimates (with their uncertainty); INLA BYM2 county effects, RW1 age, sex, year and county-year effects. If INLA is not available an empirical-Bayes Gamma-Poisson model is used."),
      tags$h4("Additional data"), tags$ul(
        tags$li("KNBS deaths: modelled deaths are scaled (or floored) to KNBS totals at the finest matching level (county/year/sex/age)."),
        tags$li("KDHS: log-prevalence per county(-year) is combined with the survey estimate by precision weighting; cases are rescaled accordingly."),
        tags$li("Programme, social protection and NCPWD register counts: adjusted cases cannot fall below the counts (lower bound)."),
        tags$li("APHRC reports, other surveys and literature prevalence estimates: each is combined with the modelled prevalence by the same precision weighting, sequentially."),
        tags$li("Utilization (e.g. OPD attendance, admissions): per-capita utilization is compared with a benchmark percentile across counties; morbidity in counties below the benchmark is scaled up by benchmark / utilization (capped), with log-normal uncertainty. Mortality is not scaled (use KNBS totals)."),
        tags$li("Literature under-ascertainment multipliers: adjusted cases are multiplied by a log-normal draw built from the estimate and 95% CI."),
        tags$li("Blank county = national (applied to all counties jointly); blank year = all years. Sources are treated as independent.")),
      tags$h4("Metrics"), tags$ul(
        tags$li("Incidence = adjusted morbid cases / population; prevalence = incidence x duration."),
        tags$li("YLL = deaths x county life expectancy at age group; YLD = prevalent cases x disability weight (Beta draws); DALY = YLL + YLD."),
        tags$li("QALYs lost = prevalent cases x (u0 - uc) + deaths x u0 x discounted remaining life expectancy."),
        tags$li("HALE (Sullivan, condition-specific): life table rebuilt from age-group life expectancy; HALE lost = LE - HALE."),
        tags$li("PAF = 1 - prod(1 - p(RR-1)/(1+p(RR-1))) across risk factors; attributable cases, deaths and DALYs.")),
      tags$p(class = "text-muted", "Tracker data cover reporting facilities only; results are model-based estimates, not census counts."))))
)

# ================================================================ SERVER =====
server <- function(input, output, session) {
  rv <- reactiveValues(d = NULL, agg = NULL, knbs = NULL, kdhs = NULL, prog = NULL,
                       res = NULL, res_all = NULL, codes = NULL, label = NULL, shp = NULL, pl = NULL, W = NULL, raw_agg = NULL)

  # ---- reference data (project folder defaults) ------------------------------
  observe({
    shp_p <- find_file(c("kenya_shape_files/gadm41_KEN_1.shp", "shape files/kenya_admin1_sf.shp"))
    if (!is.na(shp_p)) rv$shp <- tryCatch(load_shape(shp_p), error = function(e) NULL)
  })
  observe({
    req(rv$shp)
    p <- find_file(c("Life_Expenctancy (1).csv", "Life_Expenctancy (1).xlsx"))
    if (!is.na(p) && is.null(input$pop_file)) rv$pl <- tryCatch(load_pop_le(p, rv$shp$county), error = function(e) NULL)
    w <- find_file(c("Data for analysis HBTAP/Burden of Disease Analysis - facilityweights.csv"))
    if (!is.na(w) && is.null(input$w_file)) rv$W <- tryCatch(load_weights(w, rv$shp$county), error = function(e) NULL)
  })
  observeEvent(input$pop_file, { req(rv$shp)
    rv$pl <- tryCatch({ f <- input$pop_file; ext <- tools::file_ext(f$name)
      tmp <- paste0(f$datapath, ".", ext); file.copy(f$datapath, tmp); load_pop_le(tmp, rv$shp$county) },
      error = function(e) { showNotification(conditionMessage(e), type = "error"); rv$pl })
  })
  observeEvent(input$w_file, { req(rv$shp)
    rv$W <- tryCatch({ f <- input$w_file; ext <- tools::file_ext(f$name)
      tmp <- paste0(f$datapath, ".", ext); file.copy(f$datapath, tmp); load_weights(tmp, rv$shp$county) },
      error = function(e) { showNotification(conditionMessage(e), type = "error"); rv$W })
  })
  output$ref_status <- renderUI({
    ok <- function(x, l) tags$li(if (is.null(x)) tags$span(class = "text-danger", "missing: ", l)
                                 else tags$span(class = "text-success", "loaded: ", l))
    tags$ul(ok(rv$shp, "county shapefile"), ok(rv$pl, "population + life expectancy"), ok(rv$W, "facility weights"))
  })

  # ---- tracker load + clean --------------------------------------------------
  observeEvent(input$load_clean, {
    req(rv$shp)
    withProgress(message = "Loading and cleaning tracker data", value = 0.2, {
      raw <- tryCatch({
        if (input$trk_src == "upload") {
          req(input$trk_file); f <- input$trk_file
          tmp <- paste0(f$datapath, ".", tools::file_ext(f$name)); file.copy(f$datapath, tmp); read_any(tmp)
        } else if (input$trk_src == "cache") {
          p <- find_file(c("Cache/dfs_df_clean.rds", "khis_tracker.rds")); if (is.na(p)) stop("No cached tracker file found.")
          readRDS(p)
        } else {
          o <- c("df_dfs", "dfs_df")[c(exists("df_dfs", envir = globalenv()), exists("dfs_df", envir = globalenv()))]
          if (!length(o)) stop("Neither df_dfs nor dfs_df exists in the R session.")
          get(o[1], envir = globalenv())
        }
      }, error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
      req(raw)
      setProgress(0.5)
      rv$d <- tryCatch(clean_df_dfs(raw, as.integer(input$years), rv$shp$county),
                       error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
      rm(raw); gc(verbose = FALSE)
    })
    if (!is.null(rv$d)) {
      lv <- paste0("level", 1:6); lv <- lv[lv %in% names(rv$d)]
      updateSelectInput(session, "cond_col", choices = lv, selected = lv[min(4, length(lv))] %||% "level4")
      yrs <- sort(unique(rv$d$year)); updateSelectInput(session, "res_year", choices = c("All", yrs))
      rv$codes <- code_lookup(rv$d)
    }
  })
  output$trk_status <- renderUI({
    if (is.null(rv$d)) return(help_txt("No tracker data loaded yet."))
    tags$p(class = "text-success", format(nrow(rv$d), big.mark = ","), " cleaned records across ",
           length(unique(rv$d$county)), " counties.")
  })
  output$clean_tbl <- renderDT({ req(rv$d); datatable(cleaning_report_table(rv$d), rownames = FALSE,
    options = list(dom = "t", pageLength = 10)) |> formatRound("Rows", 0) })
  output$dl_clean <- downloadHandler("cleaned_df_dfs.csv", function(file) readr::write_csv(rv$d, file))

  # ---- tick-box condition selection -------------------------------------------
  sel <- reactiveValues(code = character(), level = character(), prefix = character())
  cur_mode <- reactive(input$cond_type %||% "code")
  cur_sel <- function() sel[[cur_mode()]]
  set_sel <- function(v) sel[[cur_mode()]] <- unique(v)

  cand_all <- reactive({
    req(rv$d); m <- cur_mode()
    if (m == "code") {
      req(rv$codes)
      data.frame(key = rv$codes$code, n = rv$codes$n, txt = sprintf("%s - %s (%s)", rv$codes$code, rv$codes$label, format(rv$codes$n, big.mark = ",")),
                 stringsAsFactors = FALSE)
    } else if (m == "level") {
      col <- input$cond_col; req(col %in% names(rv$d))
      tb <- sort(table(rv$d[[col]]), decreasing = TRUE); tb <- tb[nzchar(names(tb))]
      data.frame(key = names(tb), n = as.integer(tb), txt = sprintf("%s (%s)", names(tb), format(as.integer(tb), big.mark = ",")), stringsAsFactors = FALSE)
    } else {
      req(rv$codes)
      p3 <- substr(rv$codes$code, 1, 3)
      g <- data.frame(p3, n = rv$codes$n, label = rv$codes$label) |> dplyr::group_by(p3) |>
        dplyr::summarise(lab = label[which.max(n)], n = sum(n), .groups = "drop") |> dplyr::arrange(dplyr::desc(n))
      data.frame(key = g$p3, n = g$n, txt = sprintf("%s* - %s (%s)", g$p3, g$lab, format(g$n, big.mark = ",")), stringsAsFactors = FALSE)
    }
  })
  cand_shown <- reactive({
    x <- cand_all(); q <- trimws(input$cand_search %||% "")
    if (nzchar(q)) x <- x[grepl(q, x$txt, ignore.case = TRUE, fixed = TRUE), ]
    head(x, 200)
  })
  output$cand_ui <- renderUI({
    x <- cand_shown(); validate(need(nrow(x) > 0, "No matching conditions (load data in step 1 first)."))
    checkboxGroupInput("cand_pick", NULL, choiceValues = x$key, choiceNames = x$txt,
                       selected = intersect(isolate(cur_sel()), x$key), width = "100%")
  })
  observeEvent(input$cand_pick, ignoreNULL = FALSE, {
    shown <- isolate(cand_shown()$key); cur <- isolate(cur_sel())
    new <- union(setdiff(cur, shown), input$cand_pick)
    if (!setequal(new, cur)) set_sel(new)
  })
  tick <- function(keys) updateCheckboxGroupInput(session, "cand_pick", selected = keys)
  observeEvent(input$cand_all, { k <- cand_shown()$key; set_sel(union(cur_sel(), k)); tick(intersect(cur_sel(), k)) })
  observeEvent(input$cand_none, { k <- cand_shown()$key; set_sel(setdiff(cur_sel(), k)); tick(character()) })
  observeEvent(input$cand_top, {
    x <- cand_all(); top <- head(x$key, input$cand_topn); set_sel(union(cur_sel(), top))
    tick(intersect(cur_sel(), cand_shown()$key))
  })
  observeEvent(input$prefix_add, {
    p <- tolower(trimws(strsplit(input$prefix_typed, ",")[[1]])); p <- p[nzchar(p)]
    if (length(p)) { set_sel(union(cur_sel(), p)); updateTextInput(session, "prefix_typed", value = "") }
  })
  observeEvent(input$cond_col, { sel$level <- character() })

  sel_disp <- function(k) {
    m <- cur_mode()
    if (m == "code") { l <- rv$codes$label[match(k, rv$codes$code)]; paste0(k, " - ", ifelse(is.na(l), "(not in data)", l)) }
    else if (m == "prefix") paste0(k, "*") else k
  }
  output$sel_title <- renderText(paste0("2. Selected conditions (", length(cur_sel()), ") - tick to delete"))
  output$sel_ui <- renderUI({
    k <- cur_sel(); if (!length(k)) return(help_txt("Nothing selected yet."))
    checkboxGroupInput("sel_del", NULL, choiceValues = k, choiceNames = sel_disp(k), width = "100%")
  })
  observeEvent(input$sel_delete, {
    del <- input$sel_del; if (!length(del)) return(showNotification("Tick the conditions to delete first.", type = "warning"))
    set_sel(setdiff(cur_sel(), del)); tick(intersect(cur_sel(), cand_shown()$key))
  })
  observeEvent(input$sel_clear, { set_sel(character()); tick(character()) })

  # ---- aggregate + extra data --------------------------------------------------
  observeEvent(list(input$agg_file, rv$d), {
    req(input$agg_file); f <- input$agg_file
    tmp <- paste0(f$datapath, ".", tools::file_ext(f$name)); file.copy(f$datapath, tmp)
    rv$agg <- tryCatch({ a <- norm_agg(read_any(tmp), rv$d); a$county <- harmonise_county(a$county, rv$shp$county); a[!is.na(a$county), ] },
                       error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
  })
  output$agg_status <- renderUI({
    if (is.null(rv$agg)) return(NULL)
    tags$p(class = "text-success", format(nrow(rv$agg), big.mark = ","), " aggregate rows; total ",
           format(sum(rv$agg$cases), big.mark = ","), " cases",
           if ("facility_code" %in% names(rv$agg)) " (facility-level overlap will be used)")
  })
  read_up <- function(inp, kind) {
    req(inp, rv$shp); f <- inp
    tmp <- paste0(f$datapath, ".", tools::file_ext(f$name)); file.copy(f$datapath, tmp)
    tryCatch(norm_extra(read_any(tmp), kind, rv$shp$county),
             error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
  }
  observeEvent(input$knbs_file, rv$knbs <- read_up(input$knbs_file, "knbs"))
  observeEvent(input$kdhs_file, rv$kdhs <- read_up(input$kdhs_file, "kdhs"))
  observeEvent(input$prog_file, rv$prog <- read_up(input$prog_file, "prog"))
  output$kdhs_ind_ui <- renderUI({
    req(rv$kdhs, "indicator" %in% names(rv$kdhs))
    selectInput("kdhs_ind", "KDHS indicator to use", sort(unique(rv$kdhs$indicator)))
  })


  # ---- source registry + literature table -------------------------------------
  srcs <- reactiveVal(list())
  ROLE_KIND <- c(lower = "prog", prev = "kdhs", mult = "mult", util = "util", deaths = "knbs")
  ROLE_LAB  <- c(lower = "Case lower bound", prev = "Prevalence", mult = "Multiplier", util = "Utilization", deaths = "Mortality totals")
  observeEvent(input$src_add, {
    req(input$src_file, rv$shp); nm <- trimws(input$src_name)
    if (!nzchar(nm)) return(showNotification("Give the source a name.", type = "error"))
    f <- input$src_file; tmp <- paste0(f$datapath, ".", tools::file_ext(f$name)); file.copy(f$datapath, tmp)
    dat <- tryCatch(norm_extra(read_any(tmp), ROLE_KIND[[input$src_role]], rv$shp$county),
                    error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 15); NULL })
    if (is.null(dat)) return()
    l <- srcs(); l[[nm]] <- list(name = nm, type = input$src_type, role = input$src_role, data = dat); srcs(l)
    updateSelectInput(session, "src_rm", choices = names(l))
    showNotification(paste0("Added '", nm, "' (", nrow(dat), " rows)."), type = "message")
  })
  observeEvent(input$src_rm_btn, { l <- srcs(); l[[input$src_rm]] <- NULL; srcs(l)
    updateSelectInput(session, "src_rm", choices = names(l)) })
  output$src_tbl <- renderDT({
    l <- srcs(); validate(need(length(l) > 0, "No extra sources added yet."))
    datatable(data.frame(Source = names(l), Type = vapply(l, `[[`, "", "type"),
                         Use = ROLE_LAB[vapply(l, `[[`, "", "role")], Rows = vapply(l, function(x) nrow(x$data), 1L)),
              rownames = FALSE, options = list(dom = "t"))
  })
  lit <- reactiveVal(data.frame(source = "", county = "", year = NA_integer_, type = "prevalence_pct",
                                estimate = NA_real_, lower = NA_real_, upper = NA_real_, stringsAsFactors = FALSE))
  output$lit_tbl <- renderDT(datatable(lit(), editable = TRUE, rownames = FALSE, options = list(dom = "t")))
  observeEvent(input$lit_tbl_cell_edit, lit(DT::editData(lit(), input$lit_tbl_cell_edit, rownames = FALSE)))
  observeEvent(input$lit_add, lit(rbind(lit(), lit()[1, ] |> within({ source <- ""; county <- ""; year <- NA_integer_ ; estimate <- NA_real_; lower <- NA_real_; upper <- NA_real_ }))))

  lit_sources <- function() {
    x <- lit(); x <- x[!is.na(x$estimate), , drop = FALSE]
    if (!nrow(x)) return(list(prev = NULL, mult = NULL))
    cty <- ifelse(nzchar(x$county), harmonise_county(x$county, rv$shp$county), NA_character_)
    p <- x$type == "prevalence_pct"
    prev <- if (any(p)) data.frame(county = cty[p], year = as.integer(x$year[p]), prev = x$estimate[p] / 100,
                                   se = (x$upper[p] - x$lower[p]) / 3.92 / 100)
    mu <- if (any(!p)) data.frame(county = cty[!p], year = as.integer(x$year[!p]), mult = x$estimate[!p],
                                  mult_sd = (log(x$upper[!p]) - log(x$lower[!p])) / 3.92)
    list(prev = prev, mult = mu)
  }

  # risk factor table
  rf <- reactiveVal(RF_TEMPLATE)
  output$rf_tbl <- renderDT(datatable(RF_TEMPLATE, editable = TRUE, rownames = FALSE, options = list(dom = "t")))
  observeEvent(input$rf_tbl_cell_edit, { rf(DT::editData(rf(), input$rf_tbl_cell_edit, rownames = FALSE)) })

  # ---- run ---------------------------------------------------------------------
  do_run <- function(navigate = TRUE) {
    if (is.null(rv$d)) return(showNotification("Load and clean the tracker data first (step 1).", type = "error"))
    if (is.null(rv$pl) || is.null(rv$W) || is.null(rv$shp))
      return(showNotification("Reference data (population, weights, shapefile) is missing.", type = "error"))
    lab_of <- function(cd) { l <- rv$codes$label[match(cd, rv$codes$code)]; ifelse(is.na(l), "", paste0(" - ", l)) }
    conds <- if (input$cond_type == "code") {
      cd <- tolower(trimws(sel$code)); cd <- cd[nzchar(cd)]
      if (!length(cd)) return(showNotification("Tick at least one final_code in step 3.", type = "error"))
      ex <- !isTRUE(input$code_prefix)
      if (isTRUE(input$cond_split) && length(cd) > 1)
        setNames(lapply(cd, function(x) list(type = "prefix", values = x, exact = ex, match = x)), paste0(toupper(cd), lab_of(cd)))
      else setNames(list(list(type = "prefix", values = cd, exact = ex, match = cd[1])),
                    if (length(cd) == 1) paste0(toupper(cd), lab_of(cd)) else input$cond_label)
    } else if (input$cond_type == "prefix") {
      pre <- tolower(trimws(sel$prefix)); pre <- pre[nzchar(pre)]
      if (!length(pre)) return(showNotification("Tick at least one code prefix in step 3.", type = "error"))
      if (isTRUE(input$cond_split) && length(pre) > 1)
        setNames(lapply(pre, function(x) list(type = "prefix", values = x, match = x)), toupper(pre))
      else setNames(list(list(type = "prefix", values = pre, match = pre[1] %||% "")), input$cond_label)
    } else {
      v <- sel$level
      if (!length(v)) return(showNotification("Tick at least one condition in step 3.", type = "error"))
      if (isTRUE(input$cond_split) && length(v) > 1)
        setNames(lapply(v, function(x) list(type = "level", col = input$cond_col, values = x, match = x)), v)
      else setNames(list(list(type = "level", col = input$cond_col, values = v, match = v[1])), input$cond_label)
    }
    grid <- make_grid(rv$pl, sort(unique(rv$d$year)), rv$shp$county)
    knbs0 <- rv$knbs
    kdhs <- rv$kdhs
    if (!is.null(kdhs) && "indicator" %in% names(kdhs) && !is.null(input$kdhs_ind)) kdhs <- kdhs[kdhs$indicator == input$kdhs_ind, ]
    par <- list(dw = input$dw, dw_lo = input$dw_lo, dw_hi = input$dw_hi, dur = input$dur,
                u0 = input$u0, uc = input$uc, disc = input$disc, rf = rf())
    src <- srcs(); by_role <- function(r) lapply(Filter(function(z) z$role == r, src), `[[`, "data")
    L <- lit_sources()
    ad <- list(knbs = NULL, knbs_how = input$knbs_how,
               kdhs = c(if (!is.null(kdhs)) list(kdhs), by_role("prev"), if (!is.null(L$prev)) list(L$prev)),
               use_kdhs = input$use_kdhs,
               prog = c(if (!is.null(rv$prog)) list(rv$prog), by_role("lower")), use_prog = input$use_prog,
               mult = c(by_role("mult"), if (!is.null(L$mult)) list(L$mult)), dur = input$dur,
               util = by_role("util"), use_util = input$use_util, util_q = input$util_q,
               util_cap = input$util_cap, util_sd = input$util_sd)
    ad <- lapply(ad, function(z) if (is.list(z)) unname(z) else z)
    agg_all <- if (input$agg_avail == "yes") rv$agg else NULL
    agg_for <- function(nm, cd = list(match = nm)) {
      if (is.null(agg_all)) return(NULL)
      if (!"condition" %in% names(agg_all)) return(if (length(conds) == 1) agg_all else NULL)
      if (length(unique(agg_all$condition)) == 1) return(agg_all)
      a <- agg_all[grepl(cd$match %||% nm, agg_all$condition, ignore.case = TRUE, fixed = TRUE) |
                   grepl(nm, agg_all$condition, ignore.case = TRUE, fixed = TRUE), ]
      if (nrow(a)) a else NULL
    }
    if (input$agg_avail == "yes" && is.null(agg_all)) showNotification("No aggregate file loaded: Method 0 skipped.", type = "warning")
    all_res <- list(); nc <- length(conds)
    withProgress(message = "Estimating burden", value = 0, {
      for (k in seq_along(conds)) {
        nm <- names(conds)[k]
        cnt <- build_counts(rv$d, conds[[k]])
        if (!nrow(cnt)) { showNotification(paste0("No records for '", nm, "' - skipped."), type = "warning"); next }
        knbs <- knbs0
        if (!is.null(knbs) && "cause" %in% names(knbs)) {
          pat <- if (nzchar(input$knbs_cause)) input$knbs_cause else if (nc > 1) (conds[[k]]$match %||% nm) else ""
          if (nzchar(pat)) knbs <- knbs[grepl(pat, knbs$cause, ignore.case = TRUE, fixed = !nzchar(input$knbs_cause)), ]
          if (!nrow(knbs)) knbs <- NULL
        }
        ad$knbs <- unname(c(if (!is.null(knbs)) list(knbs), lapply(Filter(function(z) z$role == "deaths", src), `[[`, "data")))
        agg <- agg_for(nm, conds[[k]])
        if (!is.null(agg_all) && is.null(agg))
          showNotification(paste0("Method 0 skipped for '", nm, "': no matching condition in the aggregate file (add a condition/disease column)."), type = "warning")
        r <- tryCatch(
          run_all(cnt, grid, rv$W, agg, rv$shp, ad, par, B = input$B, sd_w = input$sd_w, use_inla = input$use_inla,
                  seed = input$seed, progress = function(m, v) setProgress((k - 1 + v) / nc, message = paste0("Estimating: ", nm, " (", k, "/", nc, ")"), detail = m)),
          error = function(e) { showNotification(paste0("Estimation failed for '", nm, "': ", conditionMessage(e)), type = "error", duration = NULL); NULL })
        if (!is.null(r)) all_res[[nm]] <- r
      }
    })
    req(length(all_res) > 0)
    rv$res_all <- all_res
    keep <- if (!navigate && isTRUE(input$res_cond %in% names(all_res))) input$res_cond else names(all_res)[1]
    updateSelectInput(session, "res_cond", choices = names(all_res), selected = keep)
    rv$res <- all_res[[keep]]; rv$label <- keep
    ms <- names(rv$res)
    sel_m <- if (!navigate) input$res_method else if (input$family == "bayes") "M5" else input$det_method
    updateSelectInput(session, "res_method", choices = setNames(ms, METHODS[ms]), selected = sel_m)
    updateSelectInput(session, "cmp_year", choices = c("All", sort(unique(rv$d$year))))
    if (navigate) nav_select("nav", "5. Results")
    else showNotification("Burden re-computed with the updated data sources.", type = "message")
  }
  observeEvent(input$run, do_run(TRUE))

  # any change to the additional data sources recomputes the burden automatically
  src_state <- debounce(reactive(list(srcs(), lit(), rv$knbs, rv$kdhs, rv$prog, input$knbs_how,
                                      input$knbs_cause, input$use_kdhs, input$use_prog, input$kdhs_ind,
                                      input$use_util, input$util_q, input$util_cap, input$util_sd)), 1500)
  observeEvent(src_state(), { req(rv$res); do_run(FALSE) }, ignoreInit = TRUE)
  output$run_status <- renderUI({
    if (is.null(rv$res)) return(NULL)
    tags$p(class = "text-success mt-2", "Done. Methods computed: ", paste(names(rv$res), collapse = ", "),
           ". Method 5 engine: ", paste(unique(attr(rv$res, "engine")), collapse = "; "))
  })


  observeEvent(input$res_cond, { req(rv$res_all, input$res_cond %in% names(rv$res_all))
    rv$res <- rv$res_all[[input$res_cond]]; rv$label <- input$res_cond })

  cond_long <- reactive({
    req(rv$res_all)
    dplyr::bind_rows(lapply(names(rv$res_all), function(cn) cbind(condition = cn, rv$res_all[[cn]][[input$res_method]]$y)))
  })
  output$cond_bar <- renderPlotly({
    x <- cond_long(); yr <- if (input$res_year == "All") max(x$year) else as.integer(input$res_year)
    x <- x[x$year == yr & x$metric == "morb", ]; validate(need(nrow(x) > 0, "No data."))
    x$condition <- factor(x$condition, x$condition[order(x$est)])
    plot_ly(x, y = ~condition, x = ~est, type = "bar", orientation = "h", marker = list(color = "#1b6ca8"),
            error_x = list(type = "data", symmetric = FALSE, array = ~hi - est, arrayminus = ~est - lo)) |>
      layout(title = paste("Adjusted cases by condition,", yr, "-", METHODS[[input$res_method]]),
             xaxis = list(title = "Adjusted cases (95% UI)"), yaxis = list(title = ""))
  })
  output$cond_tbl <- renderDT({
    x <- cond_long(); keep <- c("observed_morb", "morb", "mort", "prev", "incidence_rate", "prevalence_rate", "yll", "yld", "daly", "qaly")
    x <- x[x$metric %in% keep, ]
    x$txt <- sprintf("%s (%s - %s)", format(round(x$est, 1), big.mark = ",", trim = TRUE),
                     format(round(x$lo, 1), big.mark = ",", trim = TRUE), format(round(x$hi, 1), big.mark = ",", trim = TRUE))
    x$txt[grepl("^observed", x$metric)] <- format(round(x$est[grepl("^observed", x$metric)]), big.mark = ",", trim = TRUE)
    w <- tidyr::pivot_wider(x[, c("condition", "year", "metric", "txt")], names_from = metric, values_from = txt)
    w <- w[, c("condition", "year", intersect(keep, names(w)))]; names(w) <- c("Condition", "Year", mlab(names(w)[-(1:2)]))
    datatable(w, rownames = FALSE, filter = "top", extensions = "Buttons",
              options = list(pageLength = 20, scrollX = TRUE, dom = "Bfrtip", buttons = c("csv", "copy")))
  })

  # ---- results ---------------------------------------------------------------
  R <- reactive({ req(rv$res, input$res_method); rv$res[[input$res_method]] })
  ttl <- reactive(paste0(rv$label %||% "Condition", " - ", METHODS[[input$res_method]]))
  need_metric <- function(m) validate(need(!m %in% c("HALE", "HALE_lost"), "HALE is shown in the 'HALE & PAF' tab."))

  output$kpis <- renderUI({
    y <- R()$y; yr <- if (input$res_year == "All") max(y$year) else as.integer(input$res_year)
    y <- y[y$year == yr, ]
    box <- function(m, theme) {
      r <- y[y$metric == m, ]; if (!nrow(r)) return(NULL)
      value_box(mlab(m), format(round(r$est), big.mark = ","),
                paste0("95% UI ", format(round(r$lo), big.mark = ","), " - ", format(round(r$hi), big.mark = ",")),
                theme = theme)
    }
    layout_columns(fill = FALSE, col_widths = c(3, 3, 3, 3),
      box("observed_morb", "secondary"), box("morb", "primary"), box("mort", "danger"), box("daly", "warning"),
      box("yll", "warning"), box("yld", "warning"), box("qaly", "info"), box("prev", "primary"))
  })

  map_df <- reactive({
    m <- input$map_metric; need_metric(m)
    x <- if (input$res_year == "All") R()$c else R()$cy[R()$cy$year == as.integer(input$res_year), ]
    x <- x[x$metric == m, ]
    validate(need(nrow(x) > 0, "No data for this metric."))
    x
  })
  output$map <- renderLeaflet({
    x <- map_df(); s <- input$map_stat
    sh <- dplyr::left_join(rv$shp, x, by = "county")
    v <- sh[[s]]; pal <- colorNumeric("YlOrRd", v, na.color = "#cccccc")
    lab <- sprintf("<b>%s</b><br>%s: %s<br>95%% UI: %s - %s", sh$county, mlab(input$map_metric),
                   format(round(sh$est, 1), big.mark = ","), format(round(sh$lo, 1), big.mark = ","),
                   format(round(sh$hi, 1), big.mark = ","))
    leaflet(sh) |> addProviderTiles("CartoDB.Positron") |>
      addPolygons(fillColor = ~pal(v), fillOpacity = 0.85, weight = 1, color = "#555",
                  label = lapply(lab, htmltools::HTML), highlightOptions = highlightOptions(weight = 3)) |>
      addLegend(pal = pal, values = v, title = paste(mlab(input$map_metric), c(est = "(estimate)", lo = "(lower)", hi = "(upper)")[[s]]))
  })
  output$map3 <- renderPlot({
    x <- map_df()
    long <- tidyr::pivot_longer(x, c(lo, est, hi), names_to = "stat", values_to = "v")
    long$stat <- factor(long$stat, c("lo", "est", "hi"), c("Lower 95%", "Estimate", "Upper 95%"))
    sh <- dplyr::inner_join(rv$shp, long, by = "county")
    ggplot(sh) + geom_sf(aes(fill = v), colour = "grey30", linewidth = 0.2) + facet_wrap(~stat) +
      scale_fill_viridis_c(option = "C", name = mlab(input$map_metric), labels = scales::label_number(scale_cut = scales::cut_short_scale())) +
      labs(title = ttl(), subtitle = if (input$res_year == "All") "Average annual" else paste("Year", input$res_year)) +
      theme_void(base_size = 13) + theme(legend.position = "bottom", legend.key.width = grid::unit(2, "cm"))
  })

  output$trend <- renderPlotly({
    m <- input$map_metric; need_metric(m)
    x <- R()$y[R()$y$metric == m, ]
    p <- ggplot(x, aes(year, est)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#1b6ca8", alpha = 0.2) +
      geom_line(colour = "#1b6ca8") + geom_point(colour = "#1b6ca8") +
      scale_x_continuous(breaks = unique(x$year)) + labs(x = NULL, y = mlab(m), title = ttl()) + theme_minimal()
    ggplotly(p)
  })
  output$cty_bar <- renderPlotly({
    x <- map_df(); x$county <- factor(x$county, x$county[order(x$est)])
    plot_ly(x, y = ~county, x = ~est, type = "bar", orientation = "h", marker = list(color = "#1b6ca8"),
            error_x = list(type = "data", symmetric = FALSE, array = ~hi - est, arrayminus = ~est - lo),
            hovertemplate = "%{y}: %{x:,.1f}<extra></extra>") |>
      layout(title = ttl(), xaxis = list(title = mlab(input$map_metric)), yaxis = list(title = ""))
  })
  output$agesex <- renderPlotly({
    m <- input$map_metric; need_metric(m)
    x <- R()$as[R()$as$metric == m, ]; x$age_group <- factor(x$age_group, AGE_LEVELS)
    p <- ggplot(x, aes(age_group, est, fill = gender)) + geom_col(position = position_dodge(0.8), width = 0.75) +
      geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(0.8), width = 0.3) +
      scale_fill_manual(values = c(female = "#c0504d", male = "#1b6ca8")) +
      labs(x = "Age group", y = mlab(m), title = ttl()) + theme_minimal()
    ggplotly(p)
  })
  output$hale_plot <- renderPlotly({
    h <- R()$hale; validate(need(!is.null(h), "HALE needs life expectancy for all 18 age groups."))
    h <- h[h$county == "Kenya" & h$metric == "HALE", ]
    p <- ggplot(h, aes(year, est, colour = gender, fill = gender)) + geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.2, colour = NA) +
      geom_line() + geom_point() + scale_x_continuous(breaks = unique(h$year)) +
      labs(x = NULL, y = "HALE at birth (years)", title = paste("Condition-specific HALE -", ttl())) + theme_minimal()
    ggplotly(p)
  })
  output$paf_tbl <- renderDT({
    p <- R()$paf; validate(need(!is.null(p), "Add risk factors in step 3 to compute PAF."))
    datatable(p, rownames = FALSE, options = list(dom = "t")) |> formatRound(c("est", "lo", "hi"), 3)
  })

  tbl_data <- reactive({
    x <- R()[[input$tbl_level]]; x$metric <- mlab(x$metric); x
  })
  output$res_tbl <- renderDT({
    x <- tbl_data(); num <- intersect(c("est", "lo", "hi"), names(x))
    datatable(x, rownames = FALSE, filter = "top", extensions = "Buttons",
              options = list(pageLength = 15, scrollX = TRUE, dom = "Bfrtip", buttons = c("csv", "copy"))) |>
      formatRound(num, 2)
  })

  # ---- disease ranking ----------------------------------------------------------
  observeEvent(input$rk_run, {
    if (is.null(rv$d) || is.null(rv$pl) || is.null(rv$W)) return(showNotification("Load data and reference tables first.", type = "error"))
    by <- input$rk_by
    if (!by %in% c("icd3", "final_code") && !by %in% names(rv$d)) return(showNotification(paste(by, "is not in the tracker data."), type = "error"))
    grid <- make_grid(rv$pl, sort(unique(rv$d$year)), rv$shp$county)
    par <- list(dw = input$dw, dw_lo = input$dw_lo, dw_hi = input$dw_hi, dur = input$dur)
    yr <- if (input$rk_year == "All") NULL else as.integer(input$rk_year)
    withProgress(message = "Ranking diseases", value = 0.3, {
      rv$rank <- tryCatch(rank_diseases(rv$d, grid, rv$W, by, yr, input$rk_top, min(input$B, 300), input$sd_w, par, input$seed,
                                        shp = rv$shp, bayes = isTRUE(input$rk_bayes), use_inla = isTRUE(input$rk_inla),
                                        progress = function(m, v) setProgress(0.3 + 0.7 * v, detail = m)),
                          error = function(e) { showNotification(paste("Ranking failed:", conditionMessage(e)), type = "error", duration = NULL); NULL })
    })
  })
  observe(updateSelectInput(session, "rk_year", choices = c("All", sort(unique(rv$d$year)))))
  rk_data <- reactive({
    req(rv$rank); validate(need(!is.null(rv$rank[[input$rk_method]]), "Method 5 was not run: tick the Bayesian option and rank again."))
    x <- rv$rank[[input$rk_method]]; x <- x[x$metric == input$rk_metric, ]
    x[order(x$rank), ]
  })
  output$rk_plot <- renderPlotly({
    x <- head(rk_data(), 25); x$disease <- factor(x$disease, rev(x$disease))
    plot_ly(x, y = ~disease, x = ~est, type = "bar", orientation = "h", marker = list(color = "#1b6ca8"),
            error_x = list(type = "data", symmetric = FALSE, array = ~hi - est, arrayminus = ~est - lo),
            text = ~paste0("rank ", rank, " (", rank_lo, "-", rank_hi, ")"), hoverinfo = "text+x") |>
      layout(title = paste("Top diseases by", RANK_LAB[[input$rk_metric]], "-", METHODS[[input$rk_method]] %||% ""),
             xaxis = list(title = paste(RANK_LAB[[input$rk_metric]], "(95% UI)")), yaxis = list(title = ""))
  })
  output$rk_tbl <- renderDT({
    x <- rk_data(); x$`rank (95% interval)` <- paste0(x$rank, " (", x$rank_lo, "-", x$rank_hi, ")")
    x <- x[, c("rank", "disease", "observed_cases", "observed_deaths", "est", "lo", "hi", "rank (95% interval)")]
    datatable(x, rownames = FALSE, extensions = "Buttons", filter = "top",
              options = list(pageLength = 25, scrollX = TRUE, dom = "Bfrtip", buttons = c("csv", "copy"))) |>
      formatRound(c("observed_cases", "observed_deaths", "est", "lo", "hi"), 0)
  })

  # ---- compare methods ----------------------------------------------------------
  output$cmp_plot <- renderPlotly({
    req(rv$res); m <- input$cmp_metric; need_metric(m)
    x <- dplyr::bind_rows(lapply(names(rv$res), function(k) cbind(method = k, rv$res[[k]]$y)))
    x <- x[x$metric == m, ]
    if (input$cmp_year != "All") x <- x[x$year == as.integer(input$cmp_year), ]
    x$method <- factor(x$method, names(METHODS))
    p <- ggplot(x, aes(method, est, colour = method)) + geom_pointrange(aes(ymin = lo, ymax = hi)) +
      facet_wrap(~year, nrow = 1) + labs(x = NULL, y = mlab(m), title = paste(rv$label, "-", mlab(m))) +
      theme_minimal() + theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))
    ggplotly(p)
  })
  output$cmp_tbl <- renderDT({
    req(rv$res); m <- input$cmp_metric; need_metric(m)
    x <- dplyr::bind_rows(lapply(names(rv$res), function(k) cbind(method = METHODS[[k]], rv$res[[k]]$y)))
    x <- x[x$metric == m, c("method", "year", "est", "lo", "hi")]
    if (input$cmp_year != "All") x <- x[x$year == as.integer(input$cmp_year), ]
    datatable(x, rownames = FALSE, extensions = "Buttons", options = list(dom = "Bfrtip", buttons = c("csv", "copy"), pageLength = 20)) |>
      formatRound(c("est", "lo", "hi"), 1)
  })

  # ---- download -------------------------------------------------------------------
  output$dl_xlsx <- downloadHandler(
    filename = function() paste0("burden_results_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(file) {
      req(rv$res_all); wb <- createWorkbook()
      for (lv in c("cy", "c", "y", "as", "csy", "hale")) {
        x <- dplyr::bind_rows(lapply(names(rv$res_all), function(cn) dplyr::bind_rows(lapply(names(rv$res_all[[cn]]), function(k) {
          t <- rv$res_all[[cn]][[k]][[lv]]; if (is.null(t)) NULL else cbind(condition = cn, method = METHODS[[k]], t) }))))
        if (nrow(x)) { addWorksheet(wb, lv); writeData(wb, lv, x) }
      }
      saveWorkbook(wb, file, overwrite = TRUE)
    })
}

shinyApp(ui, server)
