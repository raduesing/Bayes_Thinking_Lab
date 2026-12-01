# ============================================================================================
# Diagnose: brms-Modell für das BEDINGTE Instrument (Golem Builder, Beispiel "Bedingtes Instrument:
# Bildung -> Einkommen (Distanz | Region)").
#
# Hintergrund: Der vom Tool erzeugte Code
#     mvbf(bf(Bildung ~ Distanz + Region), bf(Einkommen ~ Bildung + Region), rescor = TRUE)
# lieferte lokal (2 Ketten, 800 Iterationen) Schätzer -144 (SD 152) statt 2,5; ein Lauf mit 4 Ketten x 2000
# Iterationen brauchte > 25 Minuten ohne Ergebnis. Dieses Skript klärt, ob es an Skalierung / flachen Priors /
# Identifikation liegt und welche Variante robust ist. Es braucht KEIN Chrome, nur R + brms + Stan.
#
# Aufruf (Server, beliebig lange laufen lassen):
#     Rscript brms_condiv_diagnose.R                 # Standard: N = 4000, 4 Ketten x 2000 Iterationen
#     N=1000 CHAINS=2 ITER=1000 Rscript brms_condiv_diagnose.R   # kleiner/schneller
#     SMOKE=1 Rscript brms_condiv_diagnose.R         # nur Funktionstest der Kontrollvariante
# Umgebungsvariablen: N, CHAINS, ITER, CORES (Standard: = CHAINS), SEED, OUT (Ausgabeordner, Standard "condiv_out")
#
# Ausgabe (im Ordner OUT): ergebnisse.csv (eine Zeile je Variante), log.txt (laufend aktualisiert), je Variante .rds
# mit dem Fit. Jede Variante läuft in tryCatch; ein Absturz einer Variante stoppt die anderen nicht.
#
# Varianten:
#   E  Kontrolle: das EINFACHE Instrument (iv-Beispiel, Einheitsskala) mit demselben Code wie das Tool
#   A  wie vom Tool erzeugt: Rohdaten, flache Standard-Priors, rescor = TRUE
#   B  standardisierte Variablen (z-Werte), sonst wie A; Koeffizient wird auf die Rohskala zurückgerechnet
#   C  Rohdaten + schwach informative Priors (normal(0, 10) auf Steigungen, student_t auf sigma)
#   D  Rohdaten, manuelles "2SLS-Bayes": Stufe 1 -> fitted -> Stufe 2 (zum Vergleich; SD zu klein, nur Punktschätzer)
# Wahr ist 2,5 (Rohskala); bei E gilt 0,5.
# ============================================================================================
suppressMessages(library(brms))
env <- function(name, default) { v <- Sys.getenv(name); if (nzchar(v)) as.numeric(v) else default }
SMOKE  <- nzchar(Sys.getenv("SMOKE"))
N      <- if (SMOKE) 300 else env("N", 4000)
CHAINS <- if (SMOKE) 1 else env("CHAINS", 4)
ITER   <- if (SMOKE) 200 else env("ITER", 2000)
WARMUP <- floor(ITER / 2)
CORES  <- env("CORES", CHAINS)
SEED   <- env("SEED", 42)
OUT    <- if (nzchar(Sys.getenv("OUT"))) Sys.getenv("OUT") else "condiv_out"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
# Ausgabeordner muss beschreibbar sein — sonst auf tempdir() ausweichen (und laut sagen), damit nichts still verloren geht
if (!dir.exists(OUT) || file.access(OUT, 2) != 0) {
  OUT <- file.path(tempdir(), "condiv_out"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
  warning("Ausgabeordner nicht beschreibbar - weiche aus nach: ", OUT)
}
OUT <- normalizePath(OUT, mustWork = FALSE)
cat("Ausgabeordner (absolut):", OUT, "
")
logf <- file.path(OUT, "log.txt")
say <- function(...) {
  m <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", paste0(..., collapse = ""))
  cat(m, "\n"); cat(m, "\n", file = logf, append = TRUE)
}
say("Start | N=", N, " CHAINS=", CHAINS, " ITER=", ITER, " CORES=", CORES, " SEED=", SEED, " SMOKE=", SMOKE)
say(R.version.string, " | brms ", as.character(packageVersion("brms")))

# ---- Daten: exakt die Parameter des Tool-Beispiels "Bedingtes Instrument" ---------------------
set.seed(SEED)
Region    <- rnorm(N)
Begabung  <- rnorm(N)                                   # latent (unbeobachtet)
Distanz   <- rnorm(N, 4 - 1.0 * Region, 2)
Bildung   <- rnorm(N, 13 - 0.35 * Distanz + 1.0 * Begabung, 1.5)
Einkommen <- rnorm(N, 0 + 2.5 * Bildung + 4 * Begabung + 3 * Region, 8)
dat <- data.frame(Region, Distanz, Bildung, Einkommen)  # Begabung bleibt draußen
b1 <- fitted(lm(Bildung ~ Distanz + Region, dat))
say("Kontrolle in R: naiv lm(Einkommen ~ Bildung + Region) = ", round(coef(lm(Einkommen ~ Bildung + Region, dat))[2], 3),
    " | manuelles 2SLS = ", round(coef(lm(dat$Einkommen ~ b1 + dat$Region))[2], 3), " | wahr = 2.5")

res <- data.frame()
elapsed <- function(t0) as.numeric(difftime(Sys.time(), t0, units = "secs"))
add_row <- function(row) {
  res <<- rbind(res, row)
  assign("res", res, envir = globalenv())    # auch in der interaktiven Sitzung sichtbar
  ok <- tryCatch({ write.csv(res, file.path(OUT, "ergebnisse.csv"), row.names = FALSE); TRUE }, error = function(e) { message("CSV konnte nicht geschrieben werden: ", conditionMessage(e)); FALSE })
  if (!ok) tryCatch(saveRDS(res, file.path(tempdir(), "condiv_res.rds")), error = function(e) NULL)
}
record <- function(name, fit, coef_name, truth, scale_factor = 1, secs, note = "") {
  fx <- fixef(fit)
  rh  <- tryCatch(max(rhat(fit), na.rm = TRUE), error = function(e) NA)
  ess <- tryCatch(min(summary(fit)$fixed[, "Bulk_ESS"], na.rm = TRUE), error = function(e) NA)
  np  <- tryCatch(nuts_params(fit), error = function(e) NULL)
  div <- if (!is.null(np)) sum(np$Value[np$Parameter == "divergent__"]) else NA
  td  <- if (!is.null(np)) sum(np$Value[np$Parameter == "treedepth__"] >= 10) else NA
  est <- fx[coef_name, "Estimate"] * scale_factor
  sdv <- fx[coef_name, "Est.Error"] * scale_factor
  add_row(data.frame(variante = name, sekunden = round(secs), schaetzer = round(est, 3), sd = round(sdv, 3), wahr = truth,
                     abweichung_in_sd = round(abs(est - truth) / sdv, 2), max_rhat = round(rh, 3), min_bulk_ess = round(ess),
                     divergent = div, treedepth_ab_10 = td, hinweis = note))
  saveRDS(fit, file.path(OUT, paste0("fit_", name, ".rds")))
  say(name, " fertig in ", round(secs), " s | Schätzer ", round(est, 3), " (SD ", round(sdv, 3), ") | Rhat ", round(rh, 3),
      " | ESS ", round(ess), " | divergent ", div, " | treedepth>=10: ", td)
}
run <- function(name, expr) {
  say(name, " startet ...")
  t0 <- Sys.time()
  tryCatch(expr(), error = function(e) {
    say(name, " FEHLER: ", conditionMessage(e))
    add_row(data.frame(variante = name, sekunden = round(elapsed(t0)), schaetzer = NA, sd = NA, wahr = NA, abweichung_in_sd = NA,
                       max_rhat = NA, min_bulk_ess = NA, divergent = NA, treedepth_ab_10 = NA, hinweis = paste("Fehler:", conditionMessage(e))))
  })
}
mod <- function(d, priors = NULL) {
  brm(mvbf(bf(Bildung ~ Distanz + Region), bf(Einkommen ~ Bildung + Region), rescor = TRUE), data = d, prior = priors,
      chains = CHAINS, iter = ITER, warmup = WARMUP, cores = CORES, seed = SEED, refresh = 0, silent = 2)
}

# ---- E: Kontrolle mit einfachem Instrument (Einheitsskala) -------------------------------------
run("E_einfaches_IV_kontrolle", function() {
  set.seed(SEED + 1)
  Z <- rnorm(N); U <- rnorm(N); X <- rnorm(N, 0.5 * Z + 0.5 * U, 1); Y <- rnorm(N, 0.5 * X + 0.5 * U, 1)
  d <- data.frame(Z, X, Y); t0 <- Sys.time()
  f <- brm(mvbf(bf(X ~ Z), bf(Y ~ X), rescor = TRUE), data = d, chains = CHAINS, iter = ITER, warmup = WARMUP,
           cores = CORES, seed = SEED, refresh = 0, silent = 2)
  record("E_einfaches_IV_kontrolle", f, "Y_X", 0.5, 1, elapsed(t0), "wahr = 0,5 (Einheitsskala)")
})
if (SMOKE) { say("SMOKE-Test beendet (nur Kontrolle E)."); quit(status = 0) }

# ---- A: wie vom Tool erzeugt --------------------------------------------------------------------
run("A_wie_Tool_roh_flache_Priors", function() {
  t0 <- Sys.time(); f <- mod(dat)
  record("A_wie_Tool_roh_flache_Priors", f, "Einkommen_Bildung", 2.5, 1, elapsed(t0))
})

# ---- B: standardisiert --------------------------------------------------------------------------
run("B_standardisiert", function() {
  ds <- as.data.frame(scale(dat)); t0 <- Sys.time(); f <- mod(ds)
  record("B_standardisiert", f, "Einkommen_Bildung", 2.5, sd(dat$Einkommen) / sd(dat$Bildung), elapsed(t0), "auf Rohskala zurückgerechnet")
})

# ---- C: schwach informative Priors --------------------------------------------------------------
run("C_roh_schwache_Priors", function() {
  pr <- c(prior(normal(0, 10), class = "b", resp = "Einkommen"), prior(normal(0, 2), class = "b", resp = "Bildung"),
          prior(student_t(3, 0, 10), class = "sigma", resp = "Einkommen"), prior(student_t(3, 0, 3), class = "sigma", resp = "Bildung"))
  t0 <- Sys.time(); f <- mod(dat, pr)
  record("C_roh_schwache_Priors", f, "Einkommen_Bildung", 2.5, 1, elapsed(t0), "normal(0,10) auf b[Einkommen], normal(0,2) auf b[Bildung]")
})

# ---- D: manuelles 2SLS-Bayes zum Vergleich --------------------------------------------------------
run("D_manuell_2SLS_bayes", function() {
  t0 <- Sys.time()
  s1 <- brm(Bildung ~ Distanz + Region, data = dat, chains = CHAINS, iter = ITER, warmup = WARMUP, cores = CORES, seed = SEED, refresh = 0, silent = 2)
  d2 <- dat; d2$Bildung_hat <- fitted(s1)[, "Estimate"]
  s2 <- brm(Einkommen ~ Bildung_hat + Region, data = d2, chains = CHAINS, iter = ITER, warmup = WARMUP, cores = CORES, seed = SEED, refresh = 0, silent = 2)
  record("D_manuell_2SLS_bayes", s2, "Bildung_hat", 2.5, 1, elapsed(t0), "Punktschätzer ok, SD zu klein (2SLS-Problem)")
})

say("ALLE VARIANTEN FERTIG. Ergebnisse: ", file.path(OUT, "ergebnisse.csv"), " (existiert: ", file.exists(file.path(OUT, "ergebnisse.csv")), ")")
print(res, row.names = FALSE)
