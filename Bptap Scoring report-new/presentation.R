## BPTAP Panel Scoring Report -- slide deck
## Sourced from app.R once evidence/scores/scored/stats/pkg_sum exist; not
## meant to be run standalone since it has no data of its own to load.
if (!exists("scored", inherits = TRUE)) {
  stop("presentation.R expects evidence/scores/scored/stats/pkg_sum in scope -- run via app.R (source('app.R')), not directly.")
}

theme_bptap <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = BPTAP$ink),
      plot.title = ggplot2::element_text(face = "bold", colour = BPTAP$navy, size = base_size * 1.1),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      legend.position = "bottom",
      plot.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
}

# short codes for the slide sample table -- 13 full criterion names side by
# side on a 10in slide wrap mid-word, so the deck gets its own abbreviations
# while the Excel workbook (built in app.R) keeps the full CRITERIA labels
SLIDE_CRITERIA <- c(
  clinical_effectiveness                                    = "Clin. eff.",
  safety                                                     = "Safety",
  quality                                                    = "Quality",
  burden_of_disease_morbidity                                = "Burden (M)",
  burden_of_disease_mortality                                = "Burden (Mt)",
  incidence_or_occurrence_of_diseases                        = "Incidence",
  equity                                                      = "Equity",
  cost_effectiveness                                         = "Cost-eff.",
  budgetary_impact_and_affordability_of_intervention         = "Budget",
  feasibility_of_implementation_of_the_intervention          = "Feasib.",
  catastrophic_health_expenditure                            = "Catastr.",
  access_to_healthcare                                       = "Access",
  congruence_with_existing_priorities_in_the_health_sector   = "Congru."
)
SLIDE_CRITERIA_RENAME <- setNames(names(SLIDE_CRITERIA), SLIDE_CRITERIA)

######
##Plots

plot_package_summary <- function(pkg_summary) {
  df <- pkg_summary %>%
    dplyr::mutate(package = forcats::fct_reorder(package, interventions))

  ggplot2::ggplot(df, ggplot2::aes(y = package)) +
    ggplot2::geom_col(ggplot2::aes(x = services), fill = BPTAP$paper2, width = 0.62) +
    ggplot2::geom_col(ggplot2::aes(x = services_scored), fill = BPTAP$teal, width = 0.62) +
    ggplot2::geom_text(
      ggplot2::aes(x = services, label = sprintf("%d services  |  %d interventions", services, interventions)),
      hjust = -0.05, size = 3, colour = BPTAP$ink, fontface = "bold"
    ) +
    ggplot2::labs(subtitle = "teal = services with a panel score on file  |  grey = services still awaiting review") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.5))) +
    theme_bptap() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 10, face = "bold", colour = BPTAP$navy))
}

######
##Slides
## officer builds the deck placeholder-by-placeholder. Every "card" style stat
## is just a positioned textbox on a Title Only layout -- there is no native
## big-number placeholder, so ph_location() with fixed coordinates does the job.

new_deck <- function() officer::read_pptx()

add_title_slide <- function(doc, title, subtitle, footer) {
  doc %>%
    officer::add_slide(layout = "Title Slide", master = "Office Theme") %>%
    officer::ph_with(officer::block_list(officer::fpar(officer::ftext(title, officer::fp_text(bold = TRUE, font.size = 40, color = BPTAP$navy)))),
                     location = officer::ph_location_type(type = "ctrTitle")) %>%
    officer::ph_with(officer::block_list(officer::fpar(officer::ftext(subtitle, officer::fp_text(font.size = 18, color = BPTAP$ink_soft))),
                                        officer::fpar(officer::ftext(footer, officer::fp_text(font.size = 12, color = BPTAP$ink_soft)))),
                     location = officer::ph_location_type(type = "subTitle"))
}

stat_card <- function(doc, value, label, left, top, width = 2.9, height = 1.7, accent = BPTAP$teal,
                      value_size = 44, label_size = 13) {
  card_text <- officer::block_list(
    officer::fpar(officer::ftext(value, officer::fp_text(bold = TRUE, font.size = value_size, color = accent)),
                 fp_p = officer::fp_par(text.align = "center")),
    officer::fpar(officer::ftext(label, officer::fp_text(font.size = label_size, color = BPTAP$ink_soft)),
                 fp_p = officer::fp_par(text.align = "center"))
  )
  officer::ph_with(doc, card_text, location = officer::ph_location(left = left, top = top, width = width, height = height))
}

add_overview_slide <- function(doc, stats) {
  doc <- doc %>%
    officer::add_slide(layout = "Title Only", master = "Office Theme") %>%
    officer::ph_with(stats$title, location = officer::ph_location_type(type = "title"))

  doc <- stat_card(doc, format(stats$n_packages, big.mark = ","), "Packages tracked", left = 0.5, top = 2.0, accent = BPTAP$navy)
  doc <- stat_card(doc, format(stats$n_services, big.mark = ","), "Services in scope", left = 3.55, top = 2.0, accent = BPTAP$teal)
  doc <- stat_card(doc, format(stats$n_interventions, big.mark = ","), "Interventions in scope", left = 6.6, top = 2.0, accent = BPTAP$gold)

  note <- sprintf(
    "%d of %d interventions (%d of %d services) have at least one panel score on file as of %s.",
    stats$n_interventions_scored, stats$n_interventions,
    stats$n_services_scored, stats$n_services,
    format(CONFIG$report_date, "%d %b %Y")
  )
  doc %>%
    officer::ph_with(
      officer::block_list(officer::fpar(officer::ftext(note, officer::fp_text(font.size = 14, italic = TRUE, color = BPTAP$ink)))),
      location = officer::ph_location(left = 0.5, top = 4.1, width = 9, height = 1)
    )
}

## Title Only layout reserves 0.3in-1.55in for the title box, and a 2-line
## title genuinely uses that whole span -- so body content always starts at
## 1.9in regardless of whether the title wrapped, rather than assuming 1 line.
BODY_TOP <- 1.9
BODY_HEIGHT <- 4.9

add_plot_slide <- function(doc, title, gg_plot, width = 9, height = BODY_HEIGHT) {
  png_path <- tempfile(fileext = ".png")
  ggplot2::ggsave(png_path, gg_plot, width = width, height = height, dpi = 220, bg = "white")
  doc %>%
    officer::add_slide(layout = "Title Only", master = "Office Theme") %>%
    officer::ph_with(title, location = officer::ph_location_type(type = "title")) %>%
    officer::ph_with(officer::external_img(png_path, width = width, height = height),
                     location = officer::ph_location(left = 0.5, top = BODY_TOP, width = width, height = height))
}

## one bullet list, built from a block_list of fpar()s -- shared by the
## coverage/highlights panels and the notes area so wrapping stays consistent
bullet_block <- function(lines, font_size = 13, color = BPTAP$ink, bold = FALSE, padding_bottom = 6) {
  bold <- rep(bold, length.out = length(lines))
  fpars <- lapply(seq_along(lines), function(i) {
    officer::fpar(officer::ftext(lines[i], officer::fp_text(font.size = font_size, color = color, bold = bold[i])),
                 fp_p = officer::fp_par(padding.bottom = padding_bottom))
  })
  do.call(officer::block_list, fpars)
}

heading_block <- function(text, color = BPTAP$navy) {
  officer::fpar(officer::ftext(text, officer::fp_text(bold = TRUE, font.size = 13, color = color)))
}

truncate_label <- function(x, width = 52) {
  ifelse(nchar(x) > width, paste0(substr(x, 1, width - 1), "…"), x)
}

## single stacked bar -- scored vs. pending -- for one package's coverage panel
plot_coverage_bar <- function(scored_n, pending_n) {
  df <- tibble::tibble(
    status = factor(c("Pending", "Scored"), levels = c("Pending", "Scored")),
    n = c(pending_n, scored_n)
  )
  ggplot2::ggplot(df, ggplot2::aes(x = 1, y = n, fill = status)) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = c(Scored = BPTAP$teal, Pending = BPTAP$paper2), guide = "none") +
    ggplot2::theme_void()
}

## top/bottom scoring rows within one package, ranked by that row's own average
## across its 13 criteria -- a per-row composite for ranking, not a
## package-level average across services (which the deck deliberately omits).
## Kept to 2-and-2 (not 3-and-2) so the combined intervention+service label
## below has room to wrap to a second line without overflowing the panel.
service_highlights <- function(scored, pkg, top_n = 2, bottom_n = 2) {
  df <- scored %>%
    dplyr::filter(package == pkg) %>%
    dplyr::mutate(avg_score = rowMeans(dplyr::across(dplyr::all_of(names(SLIDE_CRITERIA))), na.rm = TRUE)) %>%
    dplyr::arrange(dplyr::desc(avg_score))

  n <- nrow(df)
  if (n == 0) {
    list(split = FALSE, ranked = df)
  } else if (n <= top_n + bottom_n) {
    list(split = FALSE, ranked = df)
  } else {
    list(split = TRUE, top = dplyr::slice_head(df, n = top_n), bottom = dplyr::slice_tail(df, n = bottom_n))
  }
}

## a scored row is one intervention scored *for one service* -- neither field
## alone is a reliable label: one package can have a single intervention
## scored across every service (Optical Health Services), and separately many
## interventions filed under one generic service name ("General"). Only the
## pair reliably tells rows apart, so both go on the line.
## returns list(lines=, bold=) -- bold flags the section headings so
## bullet_block can render them distinctly from the ranked rows beneath
highlight_lines <- function(hl) {
  fmt <- function(d) sprintf("%s — %s (%.1f/5)",
                             truncate_label(d$intervention, width = 30),
                             truncate_label(d$service, width = 18),
                             d$avg_score)
  if (is.null(hl$ranked) && !hl$split) return(list(lines = "No services scored yet.", bold = FALSE))
  if (!hl$split) {
    if (nrow(hl$ranked) == 0) return(list(lines = "No services scored yet.", bold = FALSE))
    lines <- c("Services scored, ranked:", fmt(hl$ranked))
    return(list(lines = lines, bold = c(TRUE, rep(FALSE, nrow(hl$ranked)))))
  }
  lines <- c("Highest scoring", fmt(hl$top), "", "Lowest scoring", fmt(hl$bottom))
  bold  <- c(TRUE, rep(FALSE, nrow(hl$top)), FALSE, TRUE, rep(FALSE, nrow(hl$bottom)))
  list(lines = lines, bold = bold)
}

## one slide per package: stat strip up top, then a coverage panel (left) next
## to a highlights panel (right) instead of a raw score table, plus a short
## notes line -- keeps every package to a single, table-free page
add_package_slide <- function(doc, pkg_row, scored) {
  pkg      <- pkg_row$package
  pending  <- pkg_row$services - pkg_row$services_scored
  panel_top <- BODY_TOP + 0.95 + 0.1
  panel_height <- 2.85
  notes_top <- panel_top + panel_height + 0.1

  doc <- doc %>%
    officer::add_slide(layout = "Title Only", master = "Office Theme") %>%
    officer::ph_with(pkg, location = officer::ph_location_type(type = "title"))

  doc <- stat_card(doc, format(pkg_row$interventions, big.mark = ","), "Interventions",
                   left = 0.5, top = BODY_TOP, width = 2.9, height = 0.95,
                   accent = BPTAP$navy, value_size = 26, label_size = 11)
  doc <- stat_card(doc, format(pkg_row$services, big.mark = ","), "Services",
                   left = 3.55, top = BODY_TOP, width = 2.9, height = 0.95,
                   accent = BPTAP$teal, value_size = 26, label_size = 11)
  doc <- stat_card(doc, scales::percent(pkg_row$pct_scored, accuracy = 1), "Scored",
                   left = 6.6, top = BODY_TOP, width = 2.9, height = 0.95,
                   accent = BPTAP$gold, value_size = 26, label_size = 11)

  ## left panel -- coverage
  doc <- doc %>%
    officer::ph_with(heading_block("COVERAGE"),
                     location = officer::ph_location(left = 0.5, top = panel_top, width = 4.3, height = 0.3))

  png_path <- tempfile(fileext = ".png")
  ggplot2::ggsave(png_path, plot_coverage_bar(pkg_row$services_scored, pending), width = 3.9, height = 0.5, dpi = 220, bg = "white")
  doc <- doc %>%
    officer::ph_with(officer::external_img(png_path, width = 3.9, height = 0.5),
                     location = officer::ph_location(left = 0.5, top = panel_top + 0.35, width = 3.9, height = 0.5))

  coverage_lines <- c(
    sprintf("%d of %d services scored (%s).", pkg_row$services_scored, pkg_row$services,
            scales::percent(pkg_row$pct_scored, accuracy = 1)),
    if (pending > 0) sprintf("%d service%s still awaiting review.", pending, if (pending == 1) "" else "s")
    else "All services scored."
  )
  doc <- doc %>%
    officer::ph_with(bullet_block(coverage_lines, font_size = 13),
                     location = officer::ph_location(left = 0.5, top = panel_top + 0.95, width = 4.0, height = panel_height - 0.95))

  ## right panel -- highlights
  doc <- doc %>%
    officer::ph_with(heading_block("HIGHLIGHTS"),
                     location = officer::ph_location(left = 5.2, top = panel_top, width = 4.3, height = 0.3))

  hl <- service_highlights(scored, pkg)
  hl_lines <- highlight_lines(hl)
  doc <- doc %>%
    officer::ph_with(bullet_block(hl_lines$lines, font_size = 11.5, bold = hl_lines$bold, padding_bottom = 4),
                     location = officer::ph_location(left = 5.2, top = panel_top + 0.35, width = 4.3, height = panel_height - 0.35))

  ## notes
  reviewer_range <- scored %>% dplyr::filter(package == pkg) %>% dplyr::pull(reviewers)
  note <- if (length(reviewer_range) > 0) {
    sprintf("Reviewed by %d–%d panel members per service. Scores are per-service, as submitted -- no averaging across services.",
            min(reviewer_range, na.rm = TRUE), max(reviewer_range, na.rm = TRUE))
  } else {
    "No panel scores on file yet for this package."
  }
  doc %>%
    officer::ph_with(
      officer::fpar(officer::ftext(note, officer::fp_text(font.size = 11, italic = TRUE, color = BPTAP$ink_soft))),
      location = officer::ph_location(left = 0.5, top = notes_top, width = 9, height = 0.9)
    )
}

add_notes_slide <- function(doc, evidence_path, scores_path) {
  bullets <- c(
    sprintf("Evidence source: %s", basename(evidence_path)),
    sprintf("Panel scores source: %s", basename(scores_path)),
    "Scores shown are exactly what the panel submitted per service -- no averaging, weighting or ranking has been applied yet.",
    "Package-level and cross-service averages are intentionally left out of this cut; they will be added once panel review is closer to complete.",
    "Each package page's highlighted score is one service's own average across its 13 criteria, used only to rank services within that package -- not an average across services.",
    "Full per-criterion detail for every scored service, across all packages, is in the companion Excel workbook -- one tab per package."
  )
  fpars <- lapply(bullets, function(b) {
    officer::fpar(officer::ftext(paste0("•  ", b), officer::fp_text(font.size = 15, color = BPTAP$ink)),
                 fp_p = officer::fp_par(padding.bottom = 10))
  })
  blocks <- do.call(officer::block_list, fpars)
  doc %>%
    officer::add_slide(layout = "Title Only", master = "Office Theme") %>%
    officer::ph_with("Notes & data sources", location = officer::ph_location_type(type = "title")) %>%
    officer::ph_with(blocks, location = officer::ph_location(left = 0.6, top = BODY_TOP, width = 8.8, height = BODY_HEIGHT))
}

build_deck <- function(evidence, scores, scored, stats, pkg_summary) {
  deck <- new_deck() %>%
    add_title_slide(
      title    = CONFIG$report_title,
      subtitle = "Evidence & panel review of packages, services and interventions",
      footer   = format(CONFIG$report_date, "%d %B %Y")
    ) %>%
    add_overview_slide(c(stats, list(title = "Overview"))) %>%
    add_plot_slide("Package coverage: scored vs. pending", plot_package_summary(pkg_summary))

  for (i in seq_len(nrow(pkg_summary))) {
    deck <- add_package_slide(deck, pkg_summary[i, ], scored)
  }

  deck %>%
    add_notes_slide(CONFIG$evidence_file, CONFIG$scores_file)
}

######
##Render

deck <- build_deck(evidence, scores, scored, stats, pkg_sum)
pptx_path <- file.path(CONFIG$output_dir, "BPTAP_Panel_Scoring_Report.pptx")
print(deck, target = pptx_path)
message("Wrote ", pptx_path)
