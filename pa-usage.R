#!/usr/bin/env Rscript
# pa-usage.R — reconstruit les statistiques de tokens des conversations Posit Assistant
# à partir des fichiers locaux (~/.posit/assistant/workspaces/...).
#
# Récupère, pour la conversation indiquée, le chemin actif (conversation.json),
# l'usage de chaque requête modèle (lm-messages.jsonl) et les appels auxiliaires
# (usage-events.jsonl : classificateur auto-mode, webfetch), agrège par modèle,
# calcule les coûts et écrit un CSV au format de l'export manuel de l'interface.
#
# Usage :
#   appelé par un hook (JSON sur stdin, champ session_id) :
#       Rscript pa-usage.R
#     → écrit token-usage-conversation-totals.csv dans PA_PROJECT_DIR (ou cwd)
#   manuel, une conversation :
#       Rscript pa-usage.R <session_id> [répertoire_de_sortie]
#   manuel, toutes les conversations :
#       Rscript pa-usage.R all [répertoire_de_sortie]
#     → un CSV <session_id>.csv par conversation
#
# Les sous-agents ne sont pas comptés (transcripts non rattachés au chemin actif).
# Compléter `prices` et `model_names` pour les nouveaux modèles.

suppressPackageStartupMessages(library(jsonlite))

home <- path.expand("~")
ws_root <- file.path(home, ".posit", "assistant", "workspaces")

# Tarifs en $ par million de tokens, dérivés de l'export manuel du 13/12/2026.
# Un modèle absent de la liste est compté en tokens mais sans coût (is_estimated).
prices <- list(
  "zai-org/GLM-5.3-Flash" = c(input = 0, output = 0.55, cache_read = 0.033, cache_write = 0.165),
  "claude-haiku-5-5"      = c(input = 0.11, output = 0.55, cache_read = 0.011, cache_write = 0.1375)
)
model_names <- c("zai-org/GLM-5.3-Flash" = "GLM 5.3 Flash",
                 "claude-haiku-5-5"      = "Claude Haiku 5.5")

cols <- c("provider_id", "provider_name", "model_id", "model_name", "request_count",
          "input_tokens", "output_tokens", "cache_read_tokens", "cache_write_tokens",
          "cache_write_5m_tokens", "cache_write_1h_tokens", "total_tokens", "is_estimated",
          "input_cost_usd", "output_cost_usd", "cache_read_cost_usd", "cache_write_cost_usd",
          "cache_write_5m_cost_usd", "cache_write_1h_cost_usd", "total_cost_usd")

`%||%` <- function(a, b) if (is.null(a)) b else a

fields <- c("req", "input", "output", "cache_read", "cache_write",
            "cache_write_5m", "cache_write_1h", "total")
zero_row <- function() setNames(rep(0, length(fields)), fields)

add_usage <- function(agg, model, u) {
  a <- agg[[model]] %||% zero_row()
  for (k in fields) if (!is.null(u[[k]])) a[[k]] <- a[[k]] + u[[k]]
  agg[[model]] <- a
  agg
}

# --- extraction ---------------------------------------------------------------

# usage dans une ligne lm-messages : objet "usage":{...} non échappé
lm_usage <- function(line) {
  m <- regexpr('(?<!\\\\)"usage":\\{[^}]*\\}', line, perl = TRUE)
  if (m == -1L) return(NULL)
  s <- substr(line, m, m + attr(m, "match.length") - 1L)
  num <- function(k) {
    r <- regmatches(s, regexpr(paste0('"', k, '":(-?\\d+)'), s, perl = TRUE))
    if (length(r) == 0L) return(0)
    as.numeric(sub(".*:", "", r))
  }
  mid <- regmatches(line, regexpr('(?<!\\\\)"modelId":"[^"]*"', line, perl = TRUE))
  mid <- if (length(mid)) sub('"$', "", sub('.*:"', "", mid)) else "inconnu"
  list(model = mid,
       input = num("inputTokens"), output = num("outputTokens"),
       cache_read = num("cacheReadTokens"), cache_write = num("cacheWriteTokens"),
       cache_write_5m = num("cacheWrite5mTokens"),
       cache_write_1h = num("cacheWrite1hTokens"), total = num("totalTokens"))
}

# chemin actif d'une conversation : ids des messages et ids lm associés
active_path <- function(conv_dir) {
  # lecture via readLines : fromJSON(<chemin>) ouvre une connexion file()
  # que le bac à sable de Posit Assistant bloque dans une session interactive
  txt <- tryCatch(readLines(file.path(conv_dir, "conversation.json"), warn = FALSE),
                  error = function(e) NULL)
  if (is.null(txt)) return(NULL)
  cj <- tryCatch(fromJSON(paste(txt, collapse = "\n"), simplifyVector = FALSE),
                 error = function(e) NULL)
  if (is.null(cj)) return(NULL)
  msgs <- cj$messages
  if (length(msgs) == 0L) return(NULL)
  by_id <- setNames(msgs, vapply(msgs, function(m) m$id %||% "", character(1)))
  kids <- list()
  for (m in msgs) {
    p <- m$parentId
    if (is.null(p)) next
    kids[[p]] <- c(kids[[p]], m$id)
  }
  actifs <- character(0)
  node <- cj$root$id
  repeat {
    kk <- kids[[node]]
    if (is.null(kk) || !length(kk)) break
    act <- Filter(function(k) isTRUE(by_id[[k]]$isActive), kk)
    if (!length(act)) break
    node <- act[1]
    actifs <- c(actifs, node)
  }
  lm_ids <- unlist(lapply(actifs, function(id) by_id[[id]]$lmMessageIds), use.names = FALSE)
  list(messages = actifs, lm = as.character(lm_ids))
}

# agrégat d'une conversation : data.frame model → requêtes et tokens
conversation_usage <- function(conv_dir) {
  path <- active_path(conv_dir)
  if (is.null(path)) return(NULL)
  lm_file <- file.path(conv_dir, "lm-messages.jsonl")
  if (!file.exists(lm_file)) return(NULL)
  wanted <- path$lm

  # 1re passe : index id lm → n° de ligne ; 2e : extraction sur les lignes utiles
  lines <- readLines(lm_file, warn = FALSE)
  idx <- list()
  for (i in seq_along(lines)) {
    r <- regmatches(lines[i], regexpr('^\\{"id":(\\d+),', lines[i], perl = TRUE))
    if (length(r)) idx[[sub(",$", "", sub('^\\{"id":', "", r))]] <- i
  }
  agg <- list()
  for (id in wanted) {
    i <- idx[[id]]
    if (is.null(i)) next
    u <- lm_usage(lines[i])
    if (is.null(u)) next
    agg <- add_usage(agg, u$model,
                     c(req = 1, u))
  }

  # appels auxiliaires (classificateur, webfetch) ancrés sur le chemin actif
  ue_file <- file.path(conv_dir, "usage-events.jsonl")
  if (file.exists(ue_file)) {
    actifs <- path$messages
    for (line in readLines(ue_file, warn = FALSE)) {
      e <- tryCatch(fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
      if (is.null(e) || !(e$anchorMessageId %in% actifs)) next
      agg <- add_usage(agg, e$modelId %||% "inconnu",
                       c(req = 1,
                         input = e$inputTokens %||% 0,
                         output = e$outputTokens %||% 0,
                         cache_read = e$cacheReadTokens %||% 0,
                         cache_write = e$cacheWriteTokens %||% 0,
                         cache_write_5m = e$cacheWrite5mTokens %||% 0,
                         cache_write_1h = e$cacheWrite1hTokens %||% 0,
                         total = e$totalTokens %||% 0))
    }
  }
  if (!length(agg)) return(NULL)
  out <- do.call(rbind, lapply(agg, function(a) as.data.frame(as.list(a))))
  cbind(model = rownames(out), out, row.names = NULL)
}

# --- CSV au format de l'export -------------------------------------------------

totals_df <- function(agg) {
  rows <- lapply(seq_len(nrow(agg)), function(i) {
    model <- agg$model[i]
    p <- prices[[model]]
    est <- is.null(p)
    cost <- function(k, rate) if (est) NA_real_ else agg[[k]][i] * rate / 1e6
    tt <- agg$total[i]
    if (tt == 0) tt <- with(agg[i, ], input + output + cache_read + cache_write)
    data.frame(provider_id = "positai", provider_name = "Posit AI Pass",
               model_id = model, model_name = model_names[[model]] %||% model,
               request_count = agg$req[i],
               input_tokens = agg$input[i], output_tokens = agg$output[i],
               cache_read_tokens = agg$cache_read[i],
               cache_write_tokens = agg$cache_write[i],
               cache_write_5m_tokens = agg$cache_write_5m[i],
               cache_write_1h_tokens = agg$cache_write_1h[i],
               total_tokens = tt,
               is_estimated = if (est) "true" else "false",
               input_cost_usd = cost("input", p["input"]),
               output_cost_usd = cost("output", p["output"]),
               cache_read_cost_usd = cost("cache_read", p["cache_read"]),
               cache_write_cost_usd = cost("cache_write", p["cache_write"]),
               cache_write_5m_cost_usd = NA_real_,
               cache_write_1h_cost_usd = NA_real_,
               stringsAsFactors = FALSE)
  })
  df <- do.call(rbind, rows)
  df$total_cost_usd <- rowSums(df[, c("input_cost_usd", "output_cost_usd",
                                      "cache_read_cost_usd", "cache_write_cost_usd")],
                               na.rm = TRUE)
  num <- vapply(df, is.numeric, logical(1))
  df[num] <- lapply(df[num], round, 5)
  tot <- as.data.frame(lapply(df, function(x) if (is.numeric(x)) sum(x, na.rm = TRUE) else ""),
                       stringsAsFactors = FALSE)
  tot$is_estimated <- if (any(df$is_estimated == "true")) "true" else "false"
  rbind(df, tot)[, cols]
}

write_totals <- function(agg, file)
  write.table(totals_df(agg), file, sep = ",", row.names = FALSE, quote = FALSE,
              na = "", fileEncoding = "UTF-8")

# --- utilitaires appelables depuis R -------------------------------------------

all_conversations <- function() {
  dirs <- list.dirs(ws_root, recursive = TRUE)
  dirs <- dirs[file.exists(file.path(dirs, "conversation.json"))]
  setNames(dirs, basename(dirs))
}

find_conversation <- function(session_id) {
  hits <- Sys.glob(file.path(ws_root, "*", session_id))
  if (!length(hits)) return(NULL)
  hits[1]
}

safe_dir <- function(d) if (!is.null(d) && dir.exists(d)) d else getwd()

# Agrège l'usage d'une conversation ; renvoie l'agrégat (invisible).
#   session_id NULL → la conversation la plus récemment modifiée
#   out_dir fourni  → écrit token-usage-conversation-totals.csv dans ce répertoire
# Exemple : source("~/.posit/assistant/hooks/pa-usage.R"); pa_usage(out_dir = ".")
pa_usage <- function(session_id = NULL, out_dir = NULL) {
  convs <- all_conversations()
  if (is.null(session_id)) {
    fi <- file.info(file.path(convs, "lm-messages.jsonl"))
    i <- order(fi$mtime, decreasing = TRUE, na.last = NA)[1L]
    if (is.na(i)) stop("aucune conversation trouvée dans ", ws_root)
    session_id <- names(convs)[i]
  }
  conv <- if (!is.null(convs[[session_id]])) convs[[session_id]] else find_conversation(session_id)
  if (is.null(conv)) stop("conversation introuvable : ", session_id)
  agg <- conversation_usage(conv)
  if (is.null(agg)) return(invisible(NULL))
  df <- totals_df(agg)
  if (!is.null(out_dir))
    write_totals(agg, file.path(out_dir, "token-usage-conversation-totals.csv"))
  invisible(df)
}

# --- programme principal (uniquement sous Rscript, pas au source()) ------------

if (sys.nframe() == 0L) {

args <- commandArgs(trailingOnly = TRUE)

if (length(args) == 0L) {
  # mode hook : JSON sur stdin
  input <- paste(readLines("stdin", warn = FALSE), collapse = "")
  payload <- tryCatch(fromJSON(input, simplifyVector = FALSE), error = function(e) NULL)
  session_id <- payload$session_id
  if (is.null(session_id)) quit(status = 0)
  conv <- find_conversation(session_id)
  if (is.null(conv)) quit(status = 0)
  agg <- conversation_usage(conv)
  if (!is.null(agg))
    write_totals(agg, file.path(safe_dir(Sys.getenv("PA_PROJECT_DIR")),
                                "token-usage-conversation-totals.csv"))
} else if (args[1] == "all") {
  out_dir <- safe_dir(if (length(args) > 1L) args[2] else NULL)
  convs <- all_conversations()
  for (id in names(convs)) {
    agg <- tryCatch(conversation_usage(convs[[id]]), error = function(e) NULL)
    if (!is.null(agg)) write_totals(agg, file.path(out_dir, paste0(id, ".csv")))
  }
  cat(length(convs), "conversations traitées dans", out_dir, "\n")
} else {
  conv <- find_conversation(args[1])
  if (is.null(conv)) {
    cat("conversation introuvable :", args[1], "\n", file = stderr())
    quit(status = 1)
  }
  out_dir <- safe_dir(if (length(args) > 1L) args[2] else NULL)
  agg <- conversation_usage(conv)
  if (!is.null(agg))
    write_totals(agg, file.path(out_dir, "token-usage-conversation-totals.csv"))
  else cat("aucune donnée d'usage trouvée\n")
}
}
