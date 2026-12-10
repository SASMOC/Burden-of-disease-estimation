# =============================================================================
# R/28_split_dashboard.R - make the dashboard open faster
# -----------------------------------------------------------------------------
# The county-by-method values of single conditions are the largest part of the
# page but are only needed once a condition is chosen. They are moved out of
# dashboard/index.html into dashboard/lib/condkm.js, which the page loads in the
# background after the first screen has appeared. No figure changes.
# =============================================================================
bod_split_dashboard <- function(file = "dashboard/index.html") {
  x <- readLines(file, warn = FALSE, encoding = "UTF-8")
  i <- grep("^const D = \\{", x); stopifnot(length(i) == 1)
  D <- jsonlite::fromJSON(sub(";\\s*$", "", sub("^const D = ", "", x[i])), simplifyVector = FALSE)
  big <- which(vapply(D$cond, function(c) !is.null(c$km), TRUE))
  if (!length(big)) return(invisible(0))                      # already split
  js <- function(v) jsonlite::toJSON(v, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
  km <- stats::setNames(lapply(D$cond[big], `[[`, "km"), vapply(D$cond[big], `[[`, "", "code"))
  writeLines(paste0("window.CONDKM = ", js(km), ";"), file.path(dirname(file), "lib", "condkm.js"), useBytes = TRUE)
  for (j in big) { D$cond[[j]][["km"]] <- NULL; D$cond[[j]]$big <- TRUE }
  x[i] <- paste0("const D = ", gsub("</", "<\\/", js(D), fixed = TRUE), ";")
  writeLines(x, file, useBytes = TRUE)
  invisible(length(big))
}
