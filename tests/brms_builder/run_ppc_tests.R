# Prior-Predictive-Check-Test: erzeugt über den echten Builder (Familien x Strukturen) + PP-Check-eigene Optionen den
# brms-Code des PP-Checks (brmsCode(buildConfigA())) und prüft ihn gegen ECHTES brms:
#   parse(), validate_prior() (jeder Prior muss zu einem Modellparameter passen), make_stancode(), make_standata().
# Voraussetzung: lokaler Webserver im repo-Ordner (z. B. `py -m http.server 8731`), weil Builder und PP-Check in iframes
# über localStorage kommunizieren (file:// hat dafür keinen gemeinsamen Origin).
# Aufruf: Rscript run_ppc_tests.R [de|en] [http://localhost:8731]
suppressMessages({ library(jsonlite); library(brms) })
args <- commandArgs(TRUE); lang <- if (length(args) && args[1] %in% c("de", "en")) args[1] else "de"
base <- if (length(args) >= 2) args[2] else "http://localhost:8731"
cands <- c(Sys.getenv("CHROME"), "C:/Program Files/Google/Chrome/Application/chrome.exe",
           "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
           "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe", Sys.which("google-chrome"), Sys.which("chromium"))
chrome <- cands[nzchar(cands) & file.exists(cands)][1]; if (is.na(chrome)) stop("Chrome/Edge nicht gefunden (CHROME setzen).")
url <- paste0(base, "/tests/brms_builder/export_ppc.html?html=", lang)
dumpf <- tempfile(fileext = ".html")
system2(chrome, c("--headless=new", "--disable-gpu", "--virtual-time-budget=120000", "--dump-dom", shQuote(url)), stdout = dumpf, stderr = FALSE)
x <- paste(readLines(dumpf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
m <- regmatches(x, regexpr("JSON_BEGIN[A-Za-z0-9+/=]+JSON_END", x)); if (!length(m)) stop("Harness lieferte kein Ergebnis (Server läuft?).")
js <- rawToChar(base64_dec(sub("JSON_END", "", sub("JSON_BEGIN", "", m)))); Encoding(js) <- "UTF-8"
if (nzchar(Sys.getenv("PPC_SAVE"))) writeLines(js, Sys.getenv("PPC_SAVE"), useBytes = TRUE)
R <- fromJSON(js, simplifyVector = FALSE)
if (length(R$errors)) cat("HARNESS-FEHLER:\n", paste(unlist(R$errors), collapse = "\n"), "\n")

ppc2fam <- c(linear = "gaussian", student = "student", logistic = "bernoulli", poisson = "poisson", gamma = "Gamma", lognormal = "lognormal",
             shifted_lognormal = "shifted_lognormal", skew_normal = "skew_normal", negbinomial = "negbinomial", binomial = "binomial",
             beta_reg = "Beta", beta_binomial = "beta_binomial", zero_inflated_beta = "zero_inflated_beta",
             zero_one_inflated_beta = "zero_one_inflated_beta", cumulative = "cumulative", categorical = "categorical")
make_data <- function(fam, n = 150) {
  set.seed(1)
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x = rnorm(n)); d[["age.c"]] <- rnorm(n); d[["Reaction Time"]] <- rnorm(n); d[["Income ($)"]] <- rnorm(n)
  grp <- factor(rep(sprintf("s%02d", 1:15), length.out = n)); d$group <- grp; d$subject <- grp; d[["Subject ID"]] <- grp; d$trials <- 20L
  eta <- 0.3 * d$x1 + rnorm(n, 0, 0.5)
  d$Y <- switch(fam,
    gaussian = , student = , skew_normal = 5 + eta + rnorm(n), bernoulli = rbinom(n, 1, plogis(eta)),
    poisson = rpois(n, exp(1 + 0.3 * eta)), negbinomial = rnbinom(n, mu = exp(1 + 0.3 * eta), size = 3),
    Gamma = rgamma(n, 4, 4 / exp(1 + 0.2 * eta)), lognormal = exp(rnorm(n, 1 + 0.2 * eta, 0.4)),
    shifted_lognormal = 0.2 + exp(rnorm(n, 1 + 0.2 * eta, 0.4)), binomial = , beta_binomial = rbinom(n, 20, plogis(eta)),
    Beta = pmin(pmax(plogis(eta + rnorm(n, 0, .5)), .02), .98),
    zero_inflated_beta = ifelse(runif(n) < .15, 0, pmin(pmax(plogis(eta + rnorm(n, 0, .5)), .02), .98)),
    zero_one_inflated_beta = { b <- pmin(pmax(plogis(eta + rnorm(n, 0, .5)), .02), .98); u <- runif(n); ifelse(u < .1, 0, ifelse(u < .2, 1, b)) },
    cumulative = ordered(sample(1:4, n, TRUE)), categorical = factor(sample(c("a", "b", "c"), n, TRUE)), rnorm(n))
  d
}
fam_of <- function(code) { mm <- regmatches(code, regexpr("\n  family +=[^\n]*", code)); mm <- sub("^\n", "", mm); sub(",\\s*$", "", sub("^ *family +=\\s*", "", mm)) }
fails <- 0; checked <- 0; lines <- character()
fail <- function(tag, msg) { fails <<- fails + 1; lines <<- c(lines, sprintf("  FAIL %-44s %s", tag, substr(gsub("\n", " ", msg), 1, 230))) }
for (rec in R$results) {
  tag <- rec$tag; code <- rec$code
  ok <- tryCatch({ parse(text = code, keep.source = FALSE); TRUE }, error = function(e) conditionMessage(e))
  if (!isTRUE(ok)) { fail(tag, paste("Syntaxfehler:", ok)); next }
  fam_name <- ppc2fam[[rec$model]]; if (is.null(fam_name)) { fail(tag, paste("unbekanntes PPC-Modell", rec$model)); next }
  my_data <- make_data(fam_name); your_data <- my_data
  pre <- sub("\nfit_prior <- brm\\(.*$", "", code)
  env <- new.env(parent = globalenv()); assign("your_data", your_data, env)
  r <- tryCatch({
    eval(parse(text = pre, keep.source = FALSE), envir = env)
    fam <- eval(parse(text = fam_of(code)), envir = env)
    pr <- get("priors", env); mf <- get("model_formula", env); dat2 <- get("your_data", env)
    if (!is.null(pr)) suppressMessages(validate_prior(pr, formula = mf, data = dat2, family = fam))
    suppressMessages(make_stancode(mf, data = dat2, family = fam, prior = pr))
    suppressMessages(make_standata(mf, data = dat2, family = fam, prior = pr))
    "ok" }, error = function(e) paste("ERR:", conditionMessage(e)))
  if (!identical(r, "ok")) fail(tag, r) else checked <- checked + 1
}
cat(sprintf("Prior Predictive Check (%s): %d Konfigurationen geprüft | Fehler: %d\n", toupper(lang), checked + fails, fails))
if (length(lines)) cat(paste(lines, collapse = "\n"), "\n")
quit(status = if (fails || length(R$errors)) 1 else 0)
