# Front-Door: detectFrontDoor() darf KEINE Mediatormenge melden, die Pearls Front-Door-Kriterium verletzt
# (Fehlalarm → falscher brms/glmmTMB-Code). Orakel: Kriterium (Pearl 2009, Def. 3.3.3) direkt über dagitty::dseparated().
# findFrontDoorSets() (nur Anzeige, Mengenebene) muss dagegen GENAU die inklusionsminimalen Mengen des Orakels liefern,
# (Teilmengen aller beobachteten Knoten außer X, Y) — nichts übersehen, nichts Falsches.
# Übersehene Mengen von detectFrontDoor() (liefert den Code; konservativ) werden nur GEZÄHLT und gemeldet.
# Aufruf: Rscript test_frontdoor.R [Golem_Builder.html] [N] [seed]
source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])), "helpers.R"))
a <- test_args(default_n = 600, default_seed = 31); set.seed(a$seed)
src <- read_src(a$html)
ctx <- make_ctx(src, c(GRAPH_FUNS, "detectFrontDoor", "findFrontDoorSets"))

directed_reach <- function(edges, from, to, removed) {
  seen <- from; st <- from
  while (length(st)) { v <- st[1]; st <- st[-1]
    for (e in edges) if (e[1] == v && !(e[2] %in% removed) && !(e[2] %in% seen)) { seen <- c(seen, e[2]); st <- c(st, e[2]) } }
  to %in% seen }
criterion <- function(d, Z) {
  if (!directed_reach(d$edges, d$X, d$Y, character())) return(FALSE)       # kein kausaler Effekt
  if (directed_reach(d$edges, d$X, d$Y, Z)) return(FALSE)                  # (i) Z fängt alle gerichteten Pfade X -> Y ab
  d2 <- d; d2$edges <- Filter(function(e) e[1] != d$X, d$edges)           # (ii) X _||_ Z im Graphen ohne Kanten aus X
  if (!dseparated(dagitty(dag_string(d2)), d$X, Z, character())) return(FALSE)
  d3 <- d; d3$edges <- Filter(function(e) !(e[1] %in% Z), d$edges)        # (iii) Z _||_ Y | X im Graphen ohne Kanten aus Z
  dseparated(dagitty(dag_string(d3)), Z, d$Y, d$X) }

tot <- 0; fd_tool <- 0; fd_exist <- 0; false_pos <- 0; missed <- 0; shown <- 0; set_bad <- 0; set_total <- 0; set_nonmed <- 0
for (it in seq_len(a$n)) {
  d <- random_dag(4:7, c(.2, .55), .2, min_observed = 3)
  cand <- setdiff(setdiff(d$nm, d$lat), c(d$X, d$Y))
  sets <- lapply(seq_len(2^length(cand) - 1), function(m) cand[bitwAnd(m, 2^(seq_along(cand) - 1)) > 0])
  exist <- Filter(function(Z) criterion(d, Z), sets)
  load_dag(ctx, d)
  tool <- as.character(unlist(ctx$get("detectFrontDoor().mediators")))
  tot <- tot + 1; if (length(tool)) fd_tool <- fd_tool + 1; if (length(exist)) fd_exist <- fd_exist + 1
  if (length(tool) && !criterion(d, tool)) { false_pos <- false_pos + 1
    if (shown < 5) { shown <- shown + 1; cat("FALSE POSITIVE [front door]", dag_string(d), "\n  tool set:", tool, "\n") } }
  if (!length(tool) && length(exist)) missed <- missed + 1
  # Mengenebene (Anzeige): Orakel eingeschränkt auf Mediatoren, inklusionsminimal
  min_med <- Filter(function(Z) !any(sapply(exist, function(Z2) length(Z2) < length(Z) && all(Z2 %in% Z))), exist)
  got <- js_list_of_sets(ctx, "findFrontDoorSets()")
  set_total <- set_total + 1
  if (!identical(as.character(canon_sets(got)), as.character(canon_sets(min_med)))) { set_bad <- set_bad + 1
    if (shown < 5) { shown <- shown + 1; cat("MISMATCH [findFrontDoorSets]", mk_str <- dag_string(d), "
  tool:", canon_sets(got), "
  oracle:", canon_sets(min_med), "
") } }
}
cat("--- Front-Door vs. Pearl-Kriterium (seed ", a$seed, ") ---\n", sep = "")
cat(sprintf("DAGs mit existierender Front-Door-Menge: %d | vom Tool erkannt: %d | übersehen (nur Info, konservativ): %d\n", fd_exist, fd_tool, missed))
bad <- report("Front-Door: Fehlalarme (Code)", tot, false_pos) + report("Front-Door-Mengen (Anzeige)", set_total, set_bad)
if (bad > 0) quit(status = 1)
