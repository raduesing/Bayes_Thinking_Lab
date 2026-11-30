# Adjustierungssets: findAdjustmentSets(), findDirectAdjustmentSets(), checkAdjustmentSet() (Prüfmodus)
# gegen dagitty::adjustmentSets() / dagitty::isAdjustmentSet().
# Aufruf: Rscript test_adjustment.R [Golem_Builder.html] [N] [seed]
source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "helpers.R"))
a <- test_args(default_n = 400, default_seed = 11); set.seed(a$seed)
src <- read_src(a$html)
ctx <- make_ctx(src, c(GRAPH_FUNS, "findAdjustmentSets", "findDirectAdjustmentSets", "checkAdjustmentSet"))

st <- list(min_tot = c(0, 0), all_tot = c(0, 0), min_dir = c(0, 0), chk_tot = c(0, 0), chk_dir = c(0, 0), skipped = 0, noprop = 0)
bump <- function(k, bad) { st[[k]] <<- st[[k]] + c(1, as.integer(bad)) }
shown <- 0
show <- function(...) { if (shown < 8) { shown <<- shown + 1; cat("MISMATCH", ..., "\n") } }

for (it in seq_len(a$n)) {
  d <- random_dag(n_range = 4:9)
  ds <- dag_string(d); g <- tryCatch(dagitty(ds), error = function(e) NULL)
  if (is.null(g)) { st$skipped <- st$skipped + 1; next }
  load_dag(ctx, d)
  obs <- setdiff(d$nm, c(d$lat, d$X, d$Y))
  has_causal <- d$Y %in% dagitty::descendants(g, d$X)
  desc_x <- setdiff(dagitty::descendants(g, d$X), d$X)

  ## --- totaler Effekt: minimale Sets --------------------------------------
  tool_min <- canon_sets(js_list_of_sets(ctx, "findAdjustmentSets().minimal"))
  dg_min   <- canon_sets(lapply(adjustmentSets(g, type = "minimal"), as.character))
  ok <- identical(as.character(tool_min), as.character(dg_min))
  bump("min_tot", !ok); if (!ok) show("[total minimal]", ds, "\n  tool:", tool_min, "\n  dagitty:", dg_min)

  ## --- totaler Effekt: ALLE gültigen Sets (dagitty "all", ohne Nachkommen von X) ----
  tool_all <- canon_sets(js_list_of_sets(ctx, "findAdjustmentSets().valid"))
  dg_all   <- Filter(function(s) !any(s %in% c(desc_x, d$lat)),   # dagitty-"all" enthält auch latente Knoten
                     lapply(adjustmentSets(g, type = "all"), as.character))
  ok <- identical(as.character(tool_all), as.character(canon_sets(dg_all)))
  bump("all_tot", !ok); if (!ok) show("[total all]", ds, "\n  tool:", tool_all, "\n  dagitty:", canon_sets(dg_all))

  ## --- Prüfmodus (total): zufällige Sets ----------------------------------
  for (k in 1:6) {
    Z <- obs[runif(length(obs)) < .5]
    tool_v <- identical(ctx$eval(sprintf("checkAdjustmentSet(%s,'total').valid", jsonlite::toJSON(Z))), "true")
    dg_v <- isAdjustmentSet(g, Z)
    bump("chk_tot", tool_v != dg_v); if (tool_v != dg_v) show("[check total]", ds, " Z=", canon_set(Z), " tool:", tool_v, " dagitty:", dg_v)
  }

  ## --- direkter Effekt (nur wenn Kante X -> Y existiert) -------------------
  if (any(vapply(d$edges, function(e) e[1] == d$X && e[2] == d$Y, NA))) {
    tool_dm <- canon_sets(js_list_of_sets(ctx, "findDirectAdjustmentSets().minimal"))
    dg_dm <- canon_sets(lapply(adjustmentSets(g, effect = "direct", type = "minimal"), as.character))
    ok <- identical(as.character(tool_dm), as.character(dg_dm))
    bump("min_dir", !ok); if (!ok) show("[direct minimal]", ds, "\n  tool:", tool_dm, "\n  dagitty:", dg_dm)
    for (k in 1:6) {
      Z <- obs[runif(length(obs)) < .5]
      tool_v <- identical(ctx$eval(sprintf("checkAdjustmentSet(%s,'direct').valid", jsonlite::toJSON(Z))), "true")
      # dagitty::isAdjustmentSet kennt kein effect="direct", adjustmentSets(type="all") ebenso nicht.
      # Orakel hier: Pearl-Definition über dagitty::dseparated() im Graphen OHNE X -> Y, Z ohne Nachkommen von Y.
      d2 <- d; d2$edges <- Filter(function(e) !(e[1] == d$X && e[2] == d$Y), d$edges)
      g2 <- dagitty(dag_string(d2))
      dg_v <- dseparated(g2, d$X, d$Y, Z) && !any(Z %in% dagitty::descendants(g, d$Y))
      bump("chk_dir", tool_v != dg_v); if (tool_v != dg_v) show("[check direct]", ds, " Z=", canon_set(Z), " tool:", tool_v, " dagitty:", dg_v)
    }
  }
}
cat("--- Adjustierungssets vs. dagitty (", a$n, " Zufalls-DAGs, seed ", a$seed, ", übersprungen: ", st$skipped, ") ---\n", sep = "")
bad <- 0
for (k in c("min_tot", "all_tot", "chk_tot", "min_dir", "chk_dir")) bad <- bad + report(k, st[[k]][1], st[[k]][2])
if (bad > 0) quit(status = 1)
