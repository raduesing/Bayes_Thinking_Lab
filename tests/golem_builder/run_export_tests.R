# Export-Code-Test: lädt jedes der 9 Beispiele (totaler + direkter Effekt) im echten Tool (headless Chrome),
# holt den generierten R-Code und führt ihn in echtem R aus:
#   1. Syntax aller Generatoren (Simulation, glmmTMB, brms, Implikationstests, dagitty, Power) per parse()
#   2. Simulation, glmmTMB-Auswertung, Implikationstests und dagitty-Code werden wirklich AUSGEFÜHRT
#      (keine Fehler, keine Warnungen)
#   3. Der geschätzte Effekt muss zum simulierten Effekt passen (Pfadkoeffizienten-Produkt, |Δ| <= 4 SE),
#      sofern der Effekt identifizierbar und die Struktur linear-normal ist; sonst muss der Code vor
#      Nicht-Identifizierbarkeit warnen.
#   4. Implikationstests dürfen auf Daten, die aus dem DAG stammen, nichts "verletzt" melden.
#   5. Power-Code läuft mit stark verkleinertem N_sim ohne Fehler/NaN durch (--no-power überspringt das).
#   6. (--brms) ausgewählte brms-Codes werden wirklich gefittet (2 Ketten, kurz); Schätzer gegen den wahren Effekt.
# Aufruf: Rscript run_export_tests.R "" [N] [--brms] [--no-power]
suppressMessages({ library(jsonlite); library(dagitty) })
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])))
args <- commandArgs(TRUE); flags <- args[grepl("^--", args)]; args <- args[!grepl("^--", args)]
N <- if (length(args) >= 2) as.integer(args[2]) else 4000
do_brms <- "--brms" %in% flags    # zusätzlich echte (kurze) brms-Fits: dauert einige Minuten (Stan-Kompilierung)
do_power <- !("--no-power" %in% flags)

# ---- Chrome/Edge finden und Harness ausführen -------------------------------------------
cands <- c(Sys.getenv("CHROME"), "C:/Program Files/Google/Chrome/Application/chrome.exe",
           "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
           "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe", Sys.which("google-chrome"), Sys.which("chromium"))
chrome <- cands[nzchar(cands) & file.exists(cands)][1]
if (is.na(chrome)) stop("Weder Chrome noch Edge gefunden (Umgebungsvariable CHROME setzen).")
url <- paste0("file:///", gsub("\\\\", "/", normalizePath(file.path(here, "export_code.html"))), "?n=", N)
dumpf <- tempfile(fileext = ".html")
system2(chrome, c("--headless=new", "--disable-gpu", "--allow-file-access-from-files", "--virtual-time-budget=60000",
                  "--dump-dom", shQuote(url)), stdout = dumpf, stderr = FALSE)
x <- paste(readLines(dumpf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
m <- regmatches(x, regexpr("JSON_BEGIN[A-Za-z0-9+/=]+JSON_END", x))
if (!length(m)) stop("Harness lieferte kein Ergebnis (Seite nicht geladen?).")
js <- rawToChar(jsonlite::base64_dec(sub("JSON_END", "", sub("JSON_BEGIN", "", m)))); Encoding(js) <- "UTF-8"
if (nzchar(Sys.getenv("GB_SAVE"))) writeLines(js, Sys.getenv("GB_SAVE"), useBytes = TRUE)   # Debug: Rohdaten des Harness sichern
R <- fromJSON(js, simplifyVector = FALSE)
if (length(R$errors)) { cat("HARNESS-FEHLER:\n", paste(unlist(R$errors), collapse = "\n"), "\n"); quit(status = 1) }

# ---- Hilfsfunktionen ----------------------------------------------------------------------
IGNORE_WARN <- "Package version inconsistency|wurde unter R Version|was built under R version|reinstalling|TMB version|Please re-install|Registered S3 method|Current TMB"
run_code <- function(code, env = new.env(parent = globalenv())) {
  warns <- character(); err <- NULL
  out <- tryCatch(withCallingHandlers(
    capture.output(suppressMessages(eval(parse(text = code, keep.source = FALSE), envir = env))),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }),
    error = function(e) { err <<- conditionMessage(e); NULL })
  list(env = env, err = err, warns = warns[!grepl(IGNORE_WARN, warns)], out = out)
}
total_effect <- function(coefs, X, Y) {            # Summe über alle gerichteten Pfade X -> Y: Produkt der Kantenkoeffizienten
  ed <- strsplit(names(coefs), ">", fixed = TRUE); b <- unlist(coefs)
  walk <- function(v, acc, seen) {
    if (v == Y) return(acc)
    s <- 0; for (i in seq_along(ed)) if (ed[[i]][1] == v && !(ed[[i]][2] %in% seen)) s <- s + walk(ed[[i]][2], acc * b[i], c(seen, ed[[i]][2]))
    s }
  walk(X, 1, X) }
path_nodes <- function(coefs, X, Y) {              # alle Knoten auf gerichteten Pfaden X -> Y (ohne X)
  ed <- strsplit(names(coefs), ">", fixed = TRUE); found <- character()
  walk <- function(v, path) { if (v == Y) { found <<- c(found, path); return(invisible()) }
    for (e in ed) if (e[1] == v && !(e[2] %in% path)) walk(e[2], c(path, e[2])) }
  walk(X, character()); unique(found) }

BRMS_CHAINS <- as.integer(Sys.getenv("BRMS_CHAINS", "2")); BRMS_ITER <- as.integer(Sys.getenv("BRMS_ITER", "1500")); BRMS_CORES <- as.integer(Sys.getenv("BRMS_CORES", "2"))
BRMS_TAGS <- c("confounder/total", "confounder[X=Bernoulli,Y=Poisson]/total", "mosquito/total", "mediation_confounder/total",
               "serial_mediation/total", "iv/total", "iv[Sport=Bernoulli]/total", "frontdoor/total", "frontdoor_conf/total", "cond_iv/total")
if (nzchar(Sys.getenv("BRMS_ONLY"))) BRMS_TAGS <- strsplit(Sys.getenv("BRMS_ONLY"), ",", fixed = TRUE)[[1]]   # z. B. BRMS_ONLY="cond_iv/total,haunted/total"
fails <- 0; checked <- 0; notchecked <- character(); lines <- character()
fail <- function(tag, msg) { fails <<- fails + 1; lines <<- c(lines, sprintf("  FAIL %-44s %s", tag, msg)) }

for (rec in R$results) {
  tag <- sprintf("%s%s/%s", rec$example, if (nzchar(rec$variant)) paste0("[", rec$variant, "]") else "", rec$effect)
  # 1. Generatoren warfen keine JS-Fehler; alle Codes parsen
  for (k in names(rec$genErrors)) fail(tag, paste0("Generator ", k, " warf JS-Fehler: ", substr(rec$genErrors[[k]], 1, 120)))
  for (k in names(rec$codes)) { ok <- tryCatch({ parse(text = rec$codes[[k]], keep.source = FALSE); TRUE }, error = function(e) conditionMessage(e))
    if (!isTRUE(ok)) fail(tag, paste0("Syntaxfehler in ", k, "-Code: ", ok)) }
  # 2. Simulation ausführen
  sim <- run_code(rec$codes$sim)
  if (!is.null(sim$err)) { fail(tag, paste0("Simulation: ", sim$err)); next }
  if (length(sim$warns)) fail(tag, paste0("Simulation-Warnung: ", sim$warns[1]))
  dat <- get("dat", sim$env)
  X <- rec$X; Y <- rec$Y
  nodes_lat <- unlist(lapply(rec$nodes, function(n) if (n$latent) n$name)); coefs <- rec$coefs
  # 3. glmmTMB/IV/Front-Door-Code ausführen (auf einer Kopie der Daten) und Schätzer auslesen
  env <- new.env(parent = globalenv()); assign("dat", dat, env)
  tm <- run_code(rec$codes$tmb, env)
  if (!is.null(tm$err)) fail(tag, paste0("glmmTMB-Code: ", tm$err))
  else {
    if (length(tm$warns)) fail(tag, paste0("glmmTMB-Code Warnung: ", tm$warns[1]))
    ed <- strsplit(names(coefs), ">", fixed = TRUE)
    gs <- paste0("dag{", paste(sapply(rec$nodes, function(n) n$name), collapse = " "), " ", X, " [exposure] ", Y, " [outcome] ",
                 if (length(nodes_lat)) paste(paste0(nodes_lat, " [latent]"), collapse = " ") else "", " ",
                 paste(sapply(ed, function(e) paste(e[1], "->", e[2])), collapse = " "), "}")
    g <- dagitty(gs)
    direct <- rec$effect == "direct"; has_direct_edge <- any(sapply(ed, function(e) e[1] == X && e[2] == Y))
    ident <- length(adjustmentSets(g, effect = if (direct) "direct" else "total")) > 0
    truth <- if (direct) { if (has_direct_edge) unname(coefs[[paste0(X, ">", Y)]]) else 0 } else total_effect(coefs, X, Y)
    lin <- all(sapply(path_nodes(coefs, X, Y), function(v) grepl(paste0("(^|\n)", v, " <- rnorm\\("), rec$codes$sim)))
    edge_truth <- isTRUE(rec$edgeTruth) || (isTRUE(rec$edgeTruthDirect) && rec$effect == "direct")
    if (edge_truth) truth <- unname(coefs[[paste0(X, ">", Y)]])   # Linkskala: Kantenkoeffizient X->Y
    e <- tm$env
    getx <- function(fit) { cf <- coef(summary(fit))$cond; r <- grep(paste0("^", X, "1?$"), rownames(cf), value = TRUE)[1]; cf[r, 1:2] }
    est <- se <- NA; what <- NULL
    if (exists("fd_effect_freq", e)) { what <- "Front-Door"; est <- unname(get("fd_effect_freq", e)); truth <- total_effect(coefs, X, Y)
      se <- if (exists("beta_X_M", e)) 0.1 * max(abs(unname(get("beta_X_M", e)) * unname(get("beta_M_Y", e))), .25) + 0.05 else 0.03 * abs(truth) + 0.05 }   # Mengenebene: Summe aᵢ·bᵢ
    else if (exists("fit_iv_freq", e) || exists("fit_iv_cond", e)) { what <- if (exists("fit_iv_cond", e)) "IV bedingt (ivreg)" else "IV (ivreg)"; cf <- coef(summary(get(if (exists("fit_iv_cond", e)) "fit_iv_cond" else "fit_iv_freq", e))); r <- grep(paste0("^", X, "1?$"), rownames(cf))[1]
      est <- cf[r, 1]; se <- cf[r, 2]; truth <- total_effect(coefs, X, Y) }
    else if (exists("fit_tmb", e)) { what <- "glmmTMB"; v <- getx(get("fit_tmb", e)); est <- v[[1]]; se <- v[[2]] }
    if (is.null(what)) { notchecked <- c(notchecked, paste0(tag, ": kein auswertbares Objekt im TMB-Code")) }
    else if (!ident && what == "glmmTMB") {
      if (!grepl("NICHT IDENTIFIZIERBAR", rec$codes$tmb)) fail(tag, "Effekt nicht per Adjustierung identifizierbar, Code warnt aber nicht")
      else { checked <- checked + 1; lines <- c(lines, sprintf("  ok   %-44s %s: nicht identifizierbar → Code warnt (richtig)", tag, what)) } }
    else if (!lin && !(edge_truth && what == "glmmTMB")) notchecked <- c(notchecked, paste0(tag, ": ", what, " — nicht-lineare Kette, kein einfacher Sollwert"))
    else {
      checked <- checked + 1; d <- abs(est - truth)
      if (d > 4 * se) fail(tag, sprintf("%s: Schätzer %.3f vs. wahr %.3f (|Δ|=%.3f > 4·SE=%.3f)", what, est, truth, d, 4 * se))
      else lines <- c(lines, sprintf("  ok   %-44s %s: Schätzer %.3f, wahr %.3f (SE %.3f)", tag, what, est, truth, se)) }
  }
  # 3b. brms-Code real fitten (nur --brms, nur ausgewählte Fälle): Posterior-Mittel vs. wahrer Effekt
  if (do_brms && tag %in% BRMS_TAGS) {
    code <- rec$codes$brms
    samp <- sprintf("chains = %d, iter = %d, warmup = %d, cores = %d, refresh = 0, silent = 2", BRMS_CHAINS, BRMS_ITER, BRMS_ITER %/% 2, BRMS_CORES)
    code <- sub("chains = 4, iter = 2000, warmup = 1000, cores = 4", samp, code, fixed = TRUE)
    code <- sub("chains = 4, iter = 2000\n", paste0(samp, "\n"), code, fixed = TRUE)
    env4 <- new.env(parent = globalenv()); assign("dat", dat, env4)
    bm <- run_code(code, env4)
    if (!is.null(bm$err)) fail(tag, paste0("brms-Code: ", substr(bm$err, 1, 160)))
    else {
      e4 <- bm$env; truth_t <- total_effect(coefs, X, Y); est_b <- NA; se_b <- NA; what_b <- NULL
      pick <- function(fx, pat) { rr <- grep(pat, rownames(fx), value = TRUE)[1]; fx[rr, c("Estimate", "Est.Error")] }
      if (exists("total_effect", e4) && length(get("total_effect", e4)) > 10) { what_b <- "brms (Mediation)"; te <- get("total_effect", e4); est_b <- mean(te); se_b <- sd(te) }
      else if (exists("fit_iv_bayes", e4)) { what_b <- "brms (IV, rescor)"; v <- pick(brms::fixef(get("fit_iv_bayes", e4)), paste0("^", Y, "_", X, "(Num|1)?$")); est_b <- v[[1]]; se_b <- v[[2]] }
      else if (exists("fit_brms", e4)) { what_b <- "brms"; v <- pick(brms::fixef(get("fit_brms", e4)), paste0("^", X, "1?$")); est_b <- v[[1]]; se_b <- v[[2]]; if (!ident) what_b <- NULL }
      fit_obj <- NULL; for (nm in c("fit_iv_bayes", "fit_frontdoor", "fit_mediation", "fit_brms")) if (is.null(fit_obj) && exists(nm, e4)) fit_obj <- get(nm, e4)
      rh_b <- if (!is.null(fit_obj)) tryCatch(max(brms::rhat(fit_obj), na.rm = TRUE), error = function(e) NA_real_) else NA_real_
      if (is.null(what_b)) notchecked <- c(notchecked, paste0(tag, ": brms-Fit ohne auswertbares Objekt/Sollwert"))
      else if (is.na(rh_b) || rh_b > 1.05) fail(tag, sprintf("%s: Sampler nicht konvergiert (max Rhat %s) — Schätzer %.3f, SD %.3f", what_b, format(rh_b), est_b, se_b))
      else if (se_b > max(0.5 * abs(truth_t), 0.5)) fail(tag, sprintf("%s: Posterior-SD %.3f unplausibel groß (wahr %.3f) — Modell schlecht identifiziert/gemischt", what_b, se_b, truth_t))
      else if (abs(est_b - truth_t) > 4 * se_b + 0.02) fail(tag, sprintf("%s: Posterior-Mittel %.3f vs. wahr %.3f (SD %.3f)", what_b, est_b, truth_t, se_b))
      else lines <- c(lines, sprintf("  ok   %-44s %s: Posterior %.3f, wahr %.3f (SD %.3f, Rhat %.3f)", tag, what_b, est_b, truth_t, se_b, rh_b)) }
  }
  # 3c. Power-Code mit kleinem N_sim ausführen: Fehler in den Fits werden dort per tryCatch zu NA verschluckt → NaN-Prüfung
  if (do_power) {
    pcode <- sub("N_sim <- [0-9]+", "N_sim <- 8", rec$codes$power)
    env5 <- new.env(parent = globalenv()); grDevices::pdf(NULL)
    pw <- run_code(pcode, env5); grDevices::dev.off()
    if (!is.null(pw$err)) fail(tag, paste0("Power-Code: ", substr(pw$err, 1, 160)))
    else {
      if (length(pw$warns)) fail(tag, paste0("Power-Code Warnung: ", substr(pw$warns[1], 1, 140)))
      if (any(grepl("NaN|NA%", pw$out))) fail(tag, paste0("Power-Code liefert NaN/NA (alle Fits in einem Test fehlgeschlagen): ", paste(grep("NaN|NA%", pw$out, value = TRUE)[1])))
      if (!any(grepl("Power|power", pw$out))) fail(tag, "Power-Code gab keine Power-Zeile aus")
      # Direkter Effekt nicht identifizierbar (dagitty) und Mediator vorhanden -> kein "Power" für den direkten Effekt ausgeben
      if (rec$effect == "direct" && exists("ident", inherits = FALSE) && !ident && !grepl("NICHT IDENTIFIZIERBAR (kein", rec$codes$power, fixed = TRUE) && grepl("Power (Wald, direkt-Effekt)", rec$codes$power, fixed = TRUE))
        fail(tag, "Power-Code rechnet Power für einen nicht identifizierbaren direkten Effekt") } }
  # 4. Implikationstests: ausführen; auf konsistenten Daten darf nichts als verletzt gelten
  env2 <- new.env(parent = globalenv()); assign("dat", dat, env2)
  im <- run_code(rec$codes$impl, env2)
  if (!is.null(im$err)) fail(tag, paste0("Implikations-Code: ", im$err))
  else {
    if (length(im$warns)) fail(tag, paste0("Implikations-Code Warnung: ", im$warns[1]))
    if (exists("ergebnis", env2)) { er <- get("ergebnis", env2)
      if (any(is.na(er$p))) fail(tag, paste0(sum(is.na(er$p)), " Implikationstest(s) ohne p-Wert (Modell nicht schätzbar)"))
      # Das Tool selbst testet bei 5 % (Holm). Über 36+ Fälle wäre dabei ein Zufallstreffer zu erwarten -> hier strenger (0.1 %),
    # damit nur systematische Fehler (falsche Familie, falscher Koeffizient, fehlende Variable) anschlagen.
    if ("p_holm" %in% names(er) && any(er$p_holm < 0.001, na.rm = TRUE)) fail(tag, paste0("Implikationstest klar verletzt trotz DAG-konformer Daten: ", paste(er$Aussage[which(er$p_holm < 0.001)], collapse = "; "))) } }
  # 5. dagitty-Code ausführen (Grafik ins Leere)
  env3 <- new.env(parent = globalenv()); grDevices::pdf(NULL)
  dg <- run_code(rec$codes$dagitty, env3); grDevices::dev.off()
  if (!is.null(dg$err)) fail(tag, paste0("dagitty-Code: ", dg$err))
  else if (length(dg$warns)) fail(tag, paste0("dagitty-Code Warnung: ", dg$warns[1]))
}
cat("\n--- Code-Export (N =", N, ", ", length(R$results), " Beispiel×Effekt-Kombinationen) ---\n", sep = "")
cat(paste(lines, collapse = "\n"), "\n")
if (length(notchecked)) cat("\nNicht gegen einen Sollwert geprüft (Info):\n ", paste(notchecked, collapse = "\n  "), "\n")
cat(sprintf("\nEffekt-Prüfungen: %d | Fehler gesamt: %d\n", checked, fails))
if (fails > 0) quit(status = 1)
