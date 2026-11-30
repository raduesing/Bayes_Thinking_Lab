# Führt alle Golem-Builder-Tests nacheinander aus und fasst das Ergebnis zusammen.
#   Rscript run_all.R            # Standard (ca. 5–10 Minuten)
#   Rscript run_all.R quick      # kleine Stichproben (ca. 1–2 Minuten) – Schnelltest nach einer Änderung
#   Rscript run_all.R full       # große Stichproben + echte brms-Fits (30+ Minuten)
# Exit-Code 0 = alles in Ordnung, 1 = mindestens ein Test hat eine Abweichung gefunden.
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])))
mode <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else "standard"
sz <- switch(mode, quick = c(60, 80, 60, 1000), full = c(1500, 1500, 1500, 6000), c(400, 800, 600, 4000))
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
html <- file.path(here, "..", "..", "Golem_Builder.html")
jobs <- list(
  list("Adjustierungssets / Prüfmodus", "test_adjustment.R",  c(html, sz[1], 11)),
  list("Instrumente (einfach + bedingt)", "test_instruments.R", c(html, sz[2], 21)),
  list("Front-Door-Erkennung",           "test_frontdoor.R",   c(html, sz[3], 31)),
  list("Code-Export (R-Code ausführen)", "run_export_tests.R", c("", sz[4], if (mode == "full") "--brms"))
)
status <- integer(); t0 <- Sys.time()
for (j in jobs) {
  cat("\n=== ", j[[1]], " ===\n", sep = "")
  out <- suppressWarnings(system2(rscript, c(shQuote(file.path(here, j[[2]])), shQuote(j[[3]][nzchar(j[[3]]) | TRUE])), stdout = TRUE, stderr = TRUE))
  cat(grep("^Warnmeldung|^Warning|^[0-9]: Paket|wurde unter R Version", out, value = TRUE, invert = TRUE), sep = "\n")
  s <- attr(out, "status"); status <- c(status, if (is.null(s)) 0L else s)
}
cat("\n=== Zusammenfassung (", mode, ", ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min) ===\n", sep = "")
for (i in seq_along(jobs)) cat(sprintf("  %-34s %s\n", jobs[[i]][[1]], if (status[i] == 0) "OK" else "ABWEICHUNGEN GEFUNDEN"))
if (any(status != 0)) quit(status = 1)
