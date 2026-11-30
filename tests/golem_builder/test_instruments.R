# Instrumente:
#  (a) conditionalInstrumentsDagitty() (nur Anzeige) muss dagitty::instrumentalVariables() EXAKT reproduzieren
#      (gleiche Paare Z | W).
#  (b) detectInstruments() (einfache Instrumente; einzige Quelle für den brms/glmmTMB-Code) darf
#      - kein Instrument melden, das dagitty nicht als unbedingtes Instrument (W = {}) kennt  (Fehlalarm = gefährlich),
#      - kein unbedingtes dagitty-Instrument übersehen, das Ursache von X ist.
#      (dagitty listet zusätzlich Nicht-Ursachen von X, z. B. Nachkommen; die bewusst nicht.)
# Aufruf: Rscript test_instruments.R [Golem_Builder.html] [N] [seed]
source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "helpers.R"))
a <- test_args(default_n = 800, default_seed = 21); set.seed(a$seed)
src <- read_src(a$html)
blk <- regmatches(src, regexpr("(?s)// @@IV-BEGIN.*?// @@IV-END", src, perl = TRUE)); stopifnot(length(blk) == 1)
ctx <- make_ctx(src, c(GRAPH_FUNS, "detectInstruments")); ctx$eval(blk)

cnt <- c(cond = 0, cond_bad = 0, simple = 0, extra = 0, missed = 0, with_iv = 0, skipped = 0); shown <- 0
canon <- function(I, W) paste0(I, "|", paste(sort(W), collapse = ","))
run_batch <- function(n_range, p_range, p_latent) {
  for (it in seq_len(ceiling(a$n / 2))) {
    d <- random_dag(n_range, p_range, p_latent)
    g <- tryCatch(dagitty(dag_string(d)), error = function(e) NULL)
    r <- if (is.null(g)) NULL else tryCatch(instrumentalVariables(g), error = function(e) NULL)
    if (is.null(r)) { cnt["skipped"] <<- cnt["skipped"] + 1; next }   # Parse-/dagitty-Fehler: zählen, nie still ignorieren
    load_dag(ctx, d)
    ## (a) bedingte Instrumente
    exp_c <- if (length(r)) sapply(r, function(el) canon(el$I, el$Z)) else character()
    got_c <- as.character(unlist(ctx$get("conditionalInstrumentsDagitty().map(r=>r.z+'|'+r.W.slice().sort().join(','))")))
    cnt["cond"] <<- cnt["cond"] + 1; if (length(exp_c)) cnt["with_iv"] <<- cnt["with_iv"] + 1
    if (!setequal(exp_c, got_c)) { cnt["cond_bad"] <<- cnt["cond_bad"] + 1
      if (shown < 6) { shown <<- shown + 1; cat("MISMATCH [conditional]", dag_string(d), "\n  dagitty:", sort(exp_c), "\n  tool:", sort(got_c), "\n") } }
    ## (b) einfache Instrumente
    dg0 <- if (length(r)) unlist(lapply(r, function(el) if (length(el$Z) == 0) el$I)) else character()
    tool <- as.character(unlist(ctx$get("detectInstruments()")))
    miss_cause <- intersect(setdiff(dg0, tool), dagitty::ancestors(g, d$X))
    cnt["simple"] <<- cnt["simple"] + 1
    if (length(setdiff(tool, dg0))) { cnt["extra"] <<- cnt["extra"] + 1
      if (shown < 6) { shown <<- shown + 1; cat("FALSE POSITIVE [simple IV]", dag_string(d), "\n  tool:", tool, " dagitty W={}:", dg0, "\n") } }
    if (length(miss_cause)) { cnt["missed"] <<- cnt["missed"] + 1
      if (shown < 6) { shown <<- shown + 1; cat("MISSED [simple IV, cause of X]", dag_string(d), "\n  missed:", miss_cause, "\n") } }
  }
}
run_batch(4:9, c(.15, .6), .2)      # klein/dicht
run_batch(8:13, c(.08, .3), .35)    # größer/dünn, mehr Latente (bedingte Instrumente häufiger)
cat("--- Instrumente vs. dagitty (seed ", a$seed, ", übersprungen: ", cnt["skipped"], ", DAGs mit >=1 dagitty-IV: ", cnt["with_iv"], ") ---\n", sep = "")
bad <- report("bedingte Instrumente (exakt)", cnt["cond"], cnt["cond_bad"]) +
       report("einfache: Fehlalarme", cnt["simple"], cnt["extra"]) +
       report("einfache: übersehen", cnt["simple"], cnt["missed"])
if (bad > 0) quit(status = 1)
