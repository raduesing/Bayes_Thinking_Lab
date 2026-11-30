# Gemeinsame Hilfsfunktionen für die Golem-Builder-Tests.
# Idee: Zufalls-DAGs erzeugen, die JS-Funktionen aus Golem_Builder.html in V8 ausführen
# und mit dem echten dagitty (R) vergleichen. dagitty ist das Orakel.

suppressMessages({ library(dagitty); library(V8) })

# ---- Aufruf-Argumente: <html> <N> <seed> ------------------------------------
test_args <- function(default_n = 500, default_seed = 1) {
  a <- commandArgs(TRUE)
  here <- tryCatch(dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1]))), error = function(e) ".")
  html <- if (length(a) >= 1 && nzchar(a[1])) a[1] else file.path(here, "..", "..", "Golem_Builder.html")
  list(html = normalizePath(html, mustWork = TRUE),
       n = if (length(a) >= 2) as.integer(a[2]) else default_n,
       seed = if (length(a) >= 3) as.integer(a[3]) else default_seed)
}

read_src <- function(html) paste(readLines(html, encoding = "UTF-8", warn = FALSE), collapse = "\n")

# Funktion `name` samt Rumpf aus dem Quelltext schneiden (Klammerzählung)
get_js_function <- function(src, name) {
  m <- regexpr(paste0("function ", name, "("), src, fixed = TRUE)
  if (m < 0) stop("Funktion nicht gefunden: ", name)
  chars <- strsplit(substring(src, m, m + 60000), "")[[1]]
  depth <- 0; started <- FALSE
  for (k in seq_along(chars)) {
    if (chars[k] == "{") { depth <- depth + 1; started <- TRUE }
    else if (chars[k] == "}") { depth <- depth - 1; if (started && depth == 0) return(paste(chars[1:k], collapse = "")) }
  }
  stop("Klammern nicht ausgeglichen: ", name)
}

# V8-Kontext mit den benannten Funktionen und einem leeren `state`
make_ctx <- function(src, funs) {
  ctx <- v8()
  ctx$eval("var state={nodes:[],edges:[],exposure:null,outcome:null};")
  ctx$eval("function getNodeName(id){var n=state.nodes.find(function(n){return n.id===id});return n?n.name:id;}")
  for (f in funs) ctx$eval(get_js_function(src, f))
  ctx
}

GRAPH_FUNS <- c("getChildren", "getParents", "getDescendants", "findAllPaths", "isColliderTriple",
                "isBackdoorPath", "isFullyDirectedPath", "isPathActive", "dSeparated", "hasDirectedPath",
                "topologicalSort", "popcount", "buildPathString")

# ---- Zufalls-DAG -----------------------------------------------------------
# Knoten V1..Vn, Kanten nur gemäß zufälliger topologischer Ordnung (azyklisch),
# optional latente Knoten; X und Y zufällig aus den beobachteten Knoten.
random_dag <- function(n_range = 4:9, p_range = c(.15, .55), p_latent = .2, min_observed = 3) {
  repeat {
    n <- sample(n_range, 1); p <- runif(1, p_range[1], p_range[2])
    nm <- paste0("V", seq_len(n)); ord <- sample(nm); edges <- list()
    for (i in seq_len(n - 1)) for (j in (i + 1):n) if (runif(1) < p) edges[[length(edges) + 1]] <- c(ord[i], ord[j])
    lat <- nm[runif(n) < p_latent]; pool <- setdiff(nm, lat)
    if (length(pool) < min_observed) next
    xy <- sample(pool, 2)
    return(list(nm = nm, edges = edges, lat = lat, X = xy[1], Y = xy[2]))
  }
}

dag_string <- function(d) {
  e <- if (length(d$edges)) paste(sapply(d$edges, function(e) paste(e[1], "->", e[2])), collapse = " ") else ""
  paste0("dag{", paste(d$nm, collapse = " "), " ", d$X, " [exposure] ", d$Y, " [outcome] ",
         if (length(d$lat)) paste(paste0(d$lat, " [latent]"), collapse = " ") else "", " ", e, "}")
}

# DAG in den V8-Kontext laden (entspricht dem `state` des Tools)
load_dag <- function(ctx, d) {
  nodes <- paste0("[", paste(sprintf('{id:"%s",name:"%s",latent:%s}', d$nm, d$nm, ifelse(d$nm %in% d$lat, "true", "false")), collapse = ","), "]")
  edges <- paste0("[", paste(sapply(seq_along(d$edges), function(i) sprintf('{id:"e%d",from:"%s",to:"%s"}', i, d$edges[[i]][1], d$edges[[i]][2])), collapse = ","), "]")
  ctx$eval(sprintf('state.nodes=%s; state.edges=%s; state.exposure="%s"; state.outcome="%s";', nodes, edges, d$X, d$Y))
}

# Sets kanonisch vergleichbar machen
canon_set <- function(s) paste0("{", paste(sort(as.character(s)), collapse = ","), "}")
canon_sets <- function(l) sort(vapply(l, canon_set, ""))
js_list_of_sets <- function(ctx, expr) {
  # erwartet JS-Ausdruck, der ein Array von String-Arrays liefert -> JSON -> R-Liste
  json <- ctx$eval(sprintf("JSON.stringify(%s)", expr))
  lapply(jsonlite::fromJSON(json, simplifyVector = FALSE), function(x) as.character(unlist(x)))
}

# Ergebniszeile für alle Tests
report <- function(name, total, mism, extra = "") {
  cat(sprintf("%-28s geprüft: %6d | Abweichungen: %d %s\n", name, total, mism, extra))
  invisible(mism)
}
