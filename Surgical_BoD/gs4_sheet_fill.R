# Fills the population columns of 'All Surgical Procedures' (Google Sheet 1GeHryEuM4T0uXDKMe65xHlccG9cepOJ6)
# for the 51 conditions, from the workbook made by gs4_workbook.R. Columns A-G and J are kept as in the sheet.
suppressMessages({ library(readxl); library(openxlsx); library(dplyr); library(stringr) })
RUN <- Sys.getenv("GS4_RUN", file.path("Outputs", paste0("Surgical_GS4_BoD_", format(Sys.Date(), "%Y%m%d"))))
wbf <- list.files(RUN, "^Surgical_Conditions_BoD_51_.*\\.xlsx$", full.names = TRUE)[1]
sh  <- read_excel("Surgical_BoD/cache/gs4_sheet.xlsx", sheet = "All Surgical Procedures", col_types = "text", .name_repair = "minimal")
sh  <- sh[!is.na(sh[[7]]), ]                                   # the 51 interventions with ICD-11 codes
pop <- read.xlsx(wbf, "Populations (51)") |> as_tibble()
cod <- read.xlsx(wbf, "Populations by ICD-11") |> as_tibble()
n   <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
stopifnot(nrow(sh) == nrow(pop))
out <- sh
for (i in seq_len(nrow(sh))) {
  p <- pop[i, ]; cc <- cod |> filter(No == p$No)
  stopifnot(str_squish(sh[[1]][i]) == str_squish(p$Intervention.name))
  per <- paste0(str_to_sentence(str_remove(cc$Condition, " \\[.*")), " (", cc$`ICD-11`, ", ", n(cc$`Triangulated.(in.need)`), "/yr; ", cc$Selected.source, ")", collapse = "; ")
  out[[8]][i]  <- paste0("Overall population: about ", n(p$`Population.overall.(cases/yr)`), " people a year (", p$`Overall.-.source`, "; groups: ", p$`Overall.-.groups`, "). ",
                         "Annual mean 2022-2025, Kenya.")
  out[[9]][i]  <- paste0("About ", n(p$`Population.in.need.(cases/yr,.triangulated.incl..KHIS)`), " cases a year with the listed conditions (", n(p$`In.need.as.%.of.overall`, 1), "% of the overall population), ",
                         "taking for each code the higher of M1b Level 4-6, Bayesian and KHIS aggregate: ", per, ".")
  out[[11]][i] <- p$`Target.population.number.(best)`
  out[[12]][i] <- p$`Adjusting.for.the.SHA.registration.(best)`
}
res <- out |> mutate(`Target population - low` = pop$`Target.-.low`, `Target population - high` = pop$`Target.-.high`,
                     `SHA-adjusted - low` = pop$`SHA-adjusted.-.low`, `SHA-adjusted - high` = pop$`SHA-adjusted.-.high`,
                     `Population in need (number)` = pop$`Population.in.need.(cases/yr,.triangulated.incl..KHIS)`,
                     `Population overall (number)` = pop$`Population.overall.(cases/yr)`)
res[[11]] <- as.numeric(res[[11]]); res[[12]] <- as.numeric(res[[12]])
f <- file.path(RUN, "All_Surgical_Procedures_populations_filled.xlsx")
wb <- createWorkbook(); addWorksheet(wb, "All Surgical Procedures")
writeData(wb, 1, as.data.frame(res), headerStyle = createStyle(textDecoration = "bold", fgFill = "#084887", fontColour = "#FFFFFF", wrapText = TRUE))
setColWidths(wb, 1, cols = seq_len(ncol(res)), widths = c(40, 18, 12, 10, 25, 40, 30, 60, 80, 40, 14, 14, rep(14, 6))); freezePane(wb, 1, firstRow = TRUE, firstCol = TRUE)
addStyle(wb, 1, createStyle(wrapText = TRUE, valign = "top"), rows = 2:(nrow(res) + 1), cols = 1:12, gridExpand = TRUE)
saveWorkbook(wb, f, overwrite = TRUE); cat("Written:", f, "\n")
print(as.data.frame(res[1:2, c(1, 8, 9, 11, 12)]))
