# Editable draw.io flow diagrams: one .drawio file per intervention, one flow per ICD-11 condition
# Source: Outputs/Specialized_Surgeries_Filled_20261015/package_condition_estimates_long.csv
# Open the .drawio files at app.diagrams.net, in draw.io desktop, or the VS Code "Draw.io Integration" extension.
library(readr); library(dplyr); library(stringr)

colors_cema <- c(blue = "#27aae1", orange = "#fe7501", navy = "#084887", yellow = "#efca08", green = "#497048", teal = "#006d77")
in_dir  <- "Outputs/Specialized_Surgeries_Filled_20261015"
out_dir <- file.path(in_dir, "Flow_Diagrams_drawio"); dir.create(out_dir, showWarnings = FALSE)

d <- read_csv(file.path(in_dir, "package_condition_estimates_long.csv"), show_col_types = FALSE)
cond <- d %>% filter(rowtype == "Condition") %>%
  mutate(sb = coalesce(sb, 1), sl = coalesce(sl, 1), sh = coalesce(sh, 1),
         base = tri * pb * sb, lo = tri_lo * pl * sl, hi = tri_hi * ph * sh)

n0  <- function(x) ifelse(is.na(x), "n/a", formatC(x, format = "f", digits = 0, big.mark = ","))
n1  <- function(x) ifelse(is.na(x), "n/a", ifelse(abs(x) < 10, formatC(x, format = "f", digits = 1), n0(x)))
pct <- function(x) ifelse(is.na(x), "n/a", paste0(round(100 * x), "%"))
esc <- function(x) x %>% str_replace_all("&", "&amp;") %>% str_replace_all("<", "&lt;") %>% str_replace_all(">", "&gt;") %>% str_replace_all("\"", "&quot;")
html <- function(...) paste(vapply(c(...), esc, ""), collapse = "&lt;br&gt;")    # lines joined with <br>
b    <- function(x) paste0("<b>", esc(x), "</b>")                                 # bold line (already html)
lines <- function(...) paste(c(...), collapse = "<br>")

id_n <- 1
cell <- function(value, style, x, y, w, h, parent = "1", vertex = TRUE) {
  id <- paste0("c", id_n); id_n <<- id_n + 1
  xml <- sprintf('<mxCell id="%s" value="%s" style="%s" vertex="1" parent="%s"><mxGeometry x="%d" y="%d" width="%d" height="%d" as="geometry"/></mxCell>',
                 id, esc(value), style, parent, as.integer(x), as.integer(y), as.integer(w), as.integer(h))
  list(id = id, xml = xml)
}
edge <- function(from, to, parent = "1", label = "", dashed = FALSE) {
  id <- paste0("e", id_n); id_n <<- id_n + 1
  sprintf('<mxCell id="%s" value="%s" style="edgeStyle=orthogonalEdgeStyle;rounded=1;orthogonalLoop=1;jettySize=auto;html=1;strokeWidth=2;strokeColor=#555555;endArrow=block;endFill=1;%s" edge="1" parent="%s" source="%s" target="%s"><mxGeometry relative="1" as="geometry"/></mxCell>',
          id, esc(label), if (dashed) "dashed=1;" else "", parent, from, to)
}
box <- function(fill, font = "#000000", shape = "rounded=1;arcSize=12;") {
  sprintf("%swhiteSpace=wrap;html=1;fillColor=%s;strokeColor=#333333;fontColor=%s;fontSize=13;shadow=0;", shape, fill, font)
}

flow_xml <- function(r, y0) {
  W <- 1560; H <- 250
  head <- paste0(r$entered, "  |  ", r$disease, if (isTRUE(r$incl == 0)) "   [duplicate/parent code, not counted in parent total]" else "")
  cont <- cell(esc(head) %>% (\(s) paste0("<b>", s, "</b>")) , "swimlane;startSize=34;html=1;rounded=1;arcSize=6;fillColor=#F4F8FB;swimlaneFillColor=#FFFFFF;strokeColor=#084887;fontColor=#084887;fontSize=15;align=left;spacingLeft=12;", 20, y0, W, H)
  # swimlane value is html; esc() applied inside cell() would double-escape, so build the raw cell here
  cid <- cont$id
  cont$xml <- sprintf('<mxCell id="%s" value="%s" style="%s" vertex="1" parent="1"><mxGeometry x="20" y="%d" width="%d" height="%d" as="geometry"/></mxCell>',
                      cid, paste0("&lt;b&gt;", esc(head), "&lt;/b&gt;"),
                      "swimlane;startSize=34;html=1;rounded=1;arcSize=6;fillColor=#F4F8FB;swimlaneFillColor=#FFFFFF;strokeColor=#084887;fontColor=#084887;fontSize=15;align=left;spacingLeft=12;",
                      as.integer(y0), W, H)
  cy <- 150
  P <- function(v, st, x, y, w, h) { z <- cell(v, st, x, y, w, h, parent = cid); z }
  A  <- P(lines(b("KHIS tracker"), "4 years, 2022-25", paste0("<b style='font-size:20px'>", n0(r$obs4), "</b> cases")) %>% (\(s) gsub("&", "&amp;", s, fixed = TRUE) %>% (\(t) t)), box(colors_cema["blue"]), 20, cy - 45, 150, 90)
  A$xml <- sub('value="[^"]*"', paste0('value="', esc(lines(b("KHIS tracker"), "4 years, 2022-25", paste0("<span style=\"font-size:20px\"><b>", n0(r$obs4), "</b></span> cases"))), '"'), A$xml)
  mk <- function(x, y, w, h, fill, font, shape, ...) {
    z <- cell("", box(fill, font, shape), x, y, w, h, parent = cid)
    z$xml <- sub('value=""', paste0('value="', esc(lines(...)), '"'), z$xml); z
  }
  Bx <- mk(210, cy - 45, 150, 90, colors_cema["blue"], "#000000", "rounded=1;arcSize=12;", b("Unadjusted"), paste0("<span style=\"font-size:20px\"><b>", n1(r$a_unadj), "</b></span> /yr"), "/ 4 years")
  M1 <- mk(410, cy - 62, 170, 56, "#BFE6F6", "#000000", "rounded=1;arcSize=20;", b("M1b Level 4-6"), paste0(n1(r$a_m1b), " /yr"))
  M7 <- mk(410, cy + 6, 170, 56, "#BFE6F6", "#000000", "rounded=1;arcSize=20;", b("M7 Bayesian (INLA)"), paste0(n1(r$a_m7), " /yr"))
  Dm <- mk(630, cy - 50, 140, 100, colors_cema["yellow"], "#000000", "rhombus;", b("Higher of"), "M1b, M7")
  Tr <- mk(820, cy - 50, 190, 100, colors_cema["navy"], "#FFFFFF", "rounded=1;arcSize=12;", b("Triangulated cases"),
           paste0("<span style=\"font-size:20px\"><b>", n1(r$tri), "</b></span> /yr"), paste0("95% CI ", n1(r$tri_lo), " - ", n1(r$tri_hi), " (", r$tri_src, ")"))
  Pc <- mk(1060, cy - 50, 150, 100, colors_cema["teal"], "#FFFFFF", "hexagon;perimeter=hexagonPerimeter2;size=0.15;", b("x % needing surgery"),
           paste0("<span style=\"font-size:20px\"><b>", pct(r$pb), "</b></span>"), paste0("range ", pct(r$pl), " - ", pct(r$ph), " | grade ", str_sub(r$grade, 1, 1)))
  Sh <- mk(1250, cy - 45, 120, 90, colors_cema["teal"], "#FFFFFF", "hexagon;perimeter=hexagonPerimeter2;size=0.15;", b("x procedure share"),
           paste0("<span style=\"font-size:20px\"><b>", pct(r$sb), "</b></span>"))
  Tg <- mk(1410, cy - 55, 135, 110, colors_cema["orange"], "#000000", "rounded=1;arcSize=12;strokeWidth=3;", b("TARGET"),
           paste0("<span style=\"font-size:22px\"><b>", n1(r$base), "</b></span> /yr"), paste0("range ", n1(r$lo), " - ", n1(r$hi)))
  ds <- sprintf("Evidence: %s", str_sub(coalesce(r$basis, ""), 1, 170))
  Nt <- cell(esc(paste0(ds, if (!is.na(r$claims_sha3)) paste0("   |   SHA3 condition patients (9 months, comparison): ", n1(r$claims_sha3)) else "")),
             "text;html=1;whiteSpace=wrap;align=left;verticalAlign=middle;fontSize=11;fontColor=#555555;", 20, cy + 78, W - 40, 40, parent = cid)
  els <- list(A, Bx, M1, M7, Dm, Tr, Pc, Sh, Tg, Nt)
  edges <- c(edge(A$id, Bx$id, cid), edge(Bx$id, M1$id, cid), edge(Bx$id, M7$id, cid),
             edge(M1$id, Dm$id, cid), edge(M7$id, Dm$id, cid), edge(Dm$id, Tr$id, cid),
             edge(Tr$id, Pc$id, cid), edge(Pc$id, Sh$id, cid), edge(Sh$id, Tg$id, cid))
  paste(c(cont$xml, vapply(els, `[[`, "", "xml"), edges), collapse = "\n")
}

write_drawio <- function(df, title, file) {
  id_n <<- 1
  hdr <- sprintf('<mxCell id="t0" value="%s" style="text;html=1;fontSize=22;fontStyle=1;fontColor=#084887;align=left;verticalAlign=middle;" vertex="1" parent="1"><mxGeometry x="20" y="10" width="1560" height="40" as="geometry"/></mxCell>', paste0("&lt;b&gt;", esc(title), "&lt;/b&gt;"))
  body <- vapply(seq_len(nrow(df)), function(i) flow_xml(df[i, ], 70 + (i - 1) * 285), "")
  legend <- sprintf('<mxCell id="lg" value="%s" style="text;html=1;whiteSpace=wrap;align=left;fontSize=11;fontColor=#555555;" vertex="1" parent="1"><mxGeometry x="20" y="%d" width="1560" height="40" as="geometry"/></mxCell>',
    esc("Target per year = triangulated cases (higher of M1b Level 4-6 and Bayesian M7) x % needing surgery (literature, base) x share receiving this procedure. Evidence grade: A Kenyan, B LMIC/African, C high-income, D judgement."), 70 + nrow(df) * 285)
  xml <- paste0('<mxfile host="app.diagrams.net"><diagram name="', esc(str_sub(title, 1, 60)), '" id="d1"><mxGraphModel dx="1600" dy="900" grid="0" gridSize="10" guides="1" tooltips="1" connect="1" arrows="1" fold="1" page="0" pageScale="1" math="0" shadow="0"><root><mxCell id="0"/><mxCell id="1" parent="0"/>',
                hdr, "\n", paste(body, collapse = "\n"), "\n", legend, '</root></mxGraphModel></diagram></mxfile>')
  writeLines(xml, file, useBytes = TRUE)
}

ints <- cond %>% distinct(tab, intervention) %>% arrange(tab, intervention)
for (k in seq_len(nrow(ints))) {
  df <- cond %>% filter(tab == ints$tab[k], intervention == ints$intervention[k])
  fn <- sprintf("%s_%02d_%s.drawio", ints$tab[k], k, str_sub(str_replace_all(ints$intervention[k], "[^A-Za-z0-9]+", "_"), 1, 50))
  write_drawio(df, paste0(ints$tab[k], ": ", ints$intervention[k]), file.path(out_dir, fn))
}
