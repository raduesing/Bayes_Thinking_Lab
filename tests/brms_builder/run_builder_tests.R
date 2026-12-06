# brms-Model-Builder-Test: lädt den echten Builder (headless Chrome, export_builder.html), stellt eine Matrix aus
# Familien x Modellstrukturen ein und prüft den erzeugten R-Code gegen ECHTES brms:
#   1. Der gesamte Code parst (parse()).
#   2. model_formula + priors + family werden ausgewertet; brms::validate_prior() muss alle Priors akzeptieren
#      (kein Prior ohne passenden Modellparameter, keine fehlenden group=/dpar=-Angaben).
#   3. brms::make_stancode() erzeugt ohne Fehler Stan-Code (Formel/Familie konsistent), make_standata() läuft.
# Aufruf: Rscript run_builder_tests.R [de|en] [brm]      ("brm" = zusätzlich einige kurze echte Fits)
suppressMessages({ library(jsonlite); library(brms) })
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])))
args <- commandArgs(TRUE); lang <- if (length(args) && args[1] %in% c("de", "en")) args[1] else "de"; do_fit <- "brm" %in% args
cands <- c(Sys.getenv("CHROME"), "C:/Program Files/Google/Chrome/Application/chrome.exe",
           "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
           "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe", Sys.which("google-chrome"), Sys.which("chromium"))
chrome <- cands[nzchar(cands) & file.exists(cands)][1]; if (is.na(chrome)) stop("Chrome/Edge nicht gefunden (CHROME setzen).")
url <- paste0("file:///", gsub("\\\\", "/", normalizePath(file.path(here, "export_builder.html"))), "?html=", lang)
dumpf <- tempfile(fileext = ".html")
system2(chrome, c("--headless=new", "--disable-gpu", "--allow-file-access-from-files", "--virtual-time-budget=90000", "--dump-dom", shQuote(url)), stdout = dumpf, stderr = FALSE)
x <- paste(readLines(dumpf, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
m <- regmatches(x, regexpr("JSON_BEGIN[A-Za-z0-9+/=]+JSON_END", x)); if (!length(m)) stop("Harness lieferte kein Ergebnis.")
js <- rawToChar(base64_dec(sub("JSON_END", "", sub("JSON_BEGIN", "", m)))); Encoding(js) <- "UTF-8"
if (nzchar(Sys.getenv("BB_SAVE"))) writeLines(js, Sys.getenv("BB_SAVE"), useBytes = TRUE)
R <- fromJSON(js, simplifyVector = FALSE)
if (length(R$errors)) { cat("HARNESS-FEHLER:\n", paste(unlist(R$errors), collapse = "\n"), "\n"); quit(status = 1) }

make_data <- function(fam, outcome, trials_name = "trials", group = "g", n = 150) {
  set.seed(1)
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), z = rnorm(n))
  d[["Reaction Time"]] <- rnorm(n); d[["Income ($)"]] <- rnorm(n)
  grp <- factor(rep(sprintf("s%02d", 1:15), length.out = n))
  d[[group]] <- grp; d[["g"]] <- grp; d[["Subject ID"]] <- grp; d[["subject"]] <- grp; d[[trials_name]] <- 20L; d[["trials"]] <- 20L; d[["n trials"]] <- 20L
  eta <- 0.3 * d$x1 + rnorm(n, 0, 0.5)
  y <- switch(fam,
    gaussian = , student = , skew_normal = 5 + eta + rnorm(n),
    bernoulli = rbinom(n, 1, plogis(eta)),
    poisson = rpois(n, exp(1 + 0.3 * eta)), negbinomial = rnbinom(n, mu = exp(1 + 0.3 * eta), size = 3),
    Gamma = rgamma(n, 4, 4 / exp(1 + 0.2 * eta)), lognormal = exp(rnorm(n, 1 + 0.2 * eta, 0.4)),
    shifted_lognormal = 0.2 + exp(rnorm(n, 1 + 0.2 * eta, 0.4)),
    binomial = , beta_binomial = rbinom(n, 20, plogis(eta)),
    Beta = pmin(pmax(plogis(eta + rnorm(n, 0, .5)), .02), .98),
    zero_inflated_beta = ifelse(runif(n) < .15, 0, pmin(pmax(plogis(eta + rnorm(n, 0, .5)), .02), .98)),
    zero_one_inflated_beta = { b <- pmin(pmax(plogis(eta + rnorm(n, 0, .5)), .02), .98); u <- runif(n); ifelse(u < .1, 0, ifelse(u < .2, 1, b)) },
    cumulative = ordered(sample(1:4, n, TRUE, prob = c(.2, .3, .3, .2))),
    categorical = factor(sample(c("a", "b", "c"), n, TRUE)),
    rnorm(n))
  d[[outcome]] <- y
  d
}
fam_of <- function(code) { mm <- regmatches(code, regexpr("\n  family +=[^\n]*", code)); mm <- sub("^\n", "", mm); sub(",\\s*$", "", sub("^ *family +=\\s*", "", mm)) }
fails <- 0; checked <- 0; lines <- character()
fail <- function(tag, msg) { fails <<- fails + 1; lines <<- c(lines, sprintf("  FAIL %-46s %s", tag, substr(gsub("\n", " ", msg), 1, 230))) }
for (rec in R$results) {
  tag <- paste0(rec$fam, "/", rec$tag); code <- rec$code
  ok <- tryCatch({ parse(text = code, keep.source = FALSE); TRUE }, error = function(e) conditionMessage(e))
  if (!isTRUE(ok)) { fail(tag, paste("Syntaxfehler:", ok)); next }
  outcome <- if (!is.null(rec$cfg$outcome)) rec$cfg$outcome else "y"
  tr <- if (!is.null(rec$cfg$trials)) rec$cfg$trials else "trials"; grp <- if (!is.null(rec$cfg$group)) rec$cfg$group else "g"
  my_data <- make_data(rec$fam, outcome, tr, grp)
  pre <- sub("\nfit <- brm\\(.*$", "", code)                       # alles vor dem brm()-Aufruf (model_formula + priors)
  env <- new.env(parent = globalenv()); assign("my_data", my_data, env)
  r <- tryCatch({
    eval(parse(text = pre, keep.source = FALSE), envir = env)
    fam <- eval(parse(text = fam_of(code)), envir = env)
    pr <- get("priors", env)   # NULL (leeres c()) = brms-Defaults, z. B. bei categorical
    dat2 <- get("my_data", env)   # enthält ggf. die vom Code selbst durchgeführte Spaltenumbenennung
    if (!is.null(pr)) suppressMessages(validate_prior(pr, formula = get("model_formula", env), data = dat2, family = fam))
    sc <- suppressMessages(make_stancode(get("model_formula", env), data = dat2, family = fam, prior = pr))
    sd <- suppressMessages(make_standata(get("model_formula", env), data = dat2, family = fam, prior = pr))
    "ok" }, error = function(e) paste("ERR:", conditionMessage(e)))
  if (!identical(r, "ok")) fail(tag, r) else checked <- checked + 1
}
# Optional (Argument "brm"): einige kurze ECHTE Fits (Stan-Kompilierung, 1 Kette) — der Code muss wirklich sampeln
if (do_fit) {
  fit_tags <- c("gaussian/dist+re", "Beta/dist-all-x2", "cumulative/re-slope1", "negbinomial/x1*x2", "binomial/trials-name", "zero_one_inflated_beta/x1+x2", "student/dist-all-x2")
  for (rec in R$results) {
    tag <- paste0(rec$fam, "/", rec$tag); if (!(tag %in% fit_tags)) next
    outcome <- if (!is.null(rec$cfg$outcome)) rec$cfg$outcome else "y"; tr <- if (!is.null(rec$cfg$trials)) rec$cfg$trials else "trials"; grp <- if (!is.null(rec$cfg$group)) rec$cfg$group else "g"
    env <- new.env(parent = globalenv()); assign("my_data", make_data(rec$fam, outcome, tr, grp), env)
    r <- tryCatch({
      eval(parse(text = sub("\nfit <- brm\\(.*$", "", rec$code), keep.source = FALSE), envir = env)
      fit <- suppressMessages(brm(get("model_formula", env), data = get("my_data", env), family = eval(parse(text = fam_of(rec$code)), envir = env),
                 prior = get("priors", env), iter = 400, warmup = 200, chains = 1, refresh = 0, silent = 2, seed = 1))
      sprintf("ok (%d Parameter, 1 Kette)", nrow(fixef(fit))) }, error = function(e) paste("ERR:", conditionMessage(e)))
    cat(sprintf("  Fit %-34s %s\n", tag, substr(r, 1, 160))); if (!startsWith(r, "ok")) fails <- fails + 1
  }
}
cat(sprintf("brms Model Builder (%s): %d Konfigurationen geprüft | Fehler: %d\n", toupper(lang), checked + fails, fails))
if (length(lines)) cat(paste(lines, collapse = "\n"), "\n")
quit(status = if (fails) 1 else 0)
