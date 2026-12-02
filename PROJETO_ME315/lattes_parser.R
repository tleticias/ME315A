# ==============================================================================
# lattes_parser.R
# Leitura do XML (ou ZIP) do Curriculo Lattes e avaliacao via SQLite + SQL.
# ==============================================================================

library(xml2)
library(DBI)
library(RSQLite)

normalize_issn <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  toupper(gsub("[^0-9Xx]", "", trimws(x)))
}

normalize_text <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  if (requireNamespace("stringi", quietly = TRUE)) {
    x <- stringi::stri_trans_general(x, "Latin-ASCII")
  }
  x <- tolower(x)
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[^a-z0-9]+", " ", x)
  trimws(gsub("\\s+", " ", x))
}

read_sql_file <- function(path) {
  paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

#' Extrai informacoes basicas e artigos publicados de um XML (ou ZIP) do Lattes
parse_lattes_file <- function(file_path) {
  if (!file.exists(file_path)) {
    stop("Arquivo nao encontrado: ", file_path)
  }

  xml_target <- file_path
  tmp_dir <- NULL

  if (grepl("\\.zip$", file_path, ignore.case = TRUE)) {
    tmp_dir <- tempfile("lattes_unzip_")
    dir.create(tmp_dir, recursive = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

    unzipped <- utils::unzip(file_path, exdir = tmp_dir)
    xml_candidates <- unzipped[grepl("\\.xml$", unzipped, ignore.case = TRUE)]
    if (length(xml_candidates) == 0) {
      stop("Nenhum arquivo .xml encontrado dentro do .zip enviado.")
    }
    xml_target <- xml_candidates[1]
  }

  doc <- tryCatch(
    xml2::read_xml(xml_target),
    error = function(e) stop("Erro ao ler o XML do Lattes: ", e$message)
  )

  nome_node <- xml2::xml_find_first(doc, "/CURRICULO-VITAE/DADOS-GERAIS")
  nome_docente <- if (!inherits(nome_node, "xml_missing")) {
    xml2::xml_attr(nome_node, "NOME-COMPLETO")
  } else {
    NA_character_
  }
  if (is.na(nome_docente) || !nzchar(trimws(nome_docente))) {
    nome_docente <- "Docente nao identificado no XML"
  }

  artigo_nodes <- xml2::xml_find_all(doc, "//ARTIGOS-PUBLICADOS/ARTIGO-PUBLICADO")
  if (length(artigo_nodes) == 0) {
    return(list(
      nome_docente = nome_docente,
      articles = data.frame(
        article_id = integer(0),
        article_title = character(0),
        pub_year = integer(0),
        journal_title = character(0),
        issn_raw = character(0),
        issn_norm = character(0),
        journal_norm = character(0),
        doi = character(0),
        stringsAsFactors = FALSE
      )
    ))
  }

  records <- lapply(seq_along(artigo_nodes), function(i) {
    node <- artigo_nodes[[i]]
    basicos <- xml2::xml_find_first(node, "./DADOS-BASICOS-DO-ARTIGO")
    detalhes <- xml2::xml_find_first(node, "./DETALHAMENTO-DO-ARTIGO")

    titulo <- xml2::xml_attr(basicos, "TITULO-DO-ARTIGO")
    ano_str <- xml2::xml_attr(basicos, "ANO-DO-ARTIGO")
    doi <- xml2::xml_attr(basicos, "DOI")
    revista <- xml2::xml_attr(detalhes, "TITULO-DO-PERIODICO-OU-REVISTA")
    issn <- xml2::xml_attr(detalhes, "ISSN")

    ano <- suppressWarnings(as.integer(ano_str))

    data.frame(
      article_id = i,
      article_title = ifelse(is.na(titulo), "(Sem titulo)", trimws(titulo)),
      pub_year = ano,
      journal_title = ifelse(is.na(revista), "", trimws(revista)),
      issn_raw = ifelse(is.na(issn), "", trimws(issn)),
      issn_norm = normalize_issn(issn),
      journal_norm = normalize_text(revista),
      doi = ifelse(is.na(doi), "", trimws(doi)),
      stringsAsFactors = FALSE
    )
  })

  articles <- do.call(rbind, records)
  articles <- articles[!is.na(articles$pub_year), , drop = FALSE]
  rownames(articles) <- NULL

  list(
    nome_docente = nome_docente,
    articles = articles
  )
}

#' Calcula a janela de avaliacao conforme Artigo X e Artigo Y
compute_evaluation_window <- function(
    ref_year = 2026L,
    parentalidade = FALSE,
    n_parentalidade = NULL,
    pcd = FALSE,
    licenca_medica_meses = 0L,
    include_ref_year = FALSE
) {
  base_years <- 4L
  par_count <- if (!is.null(n_parentalidade) && !is.na(n_parentalidade)) {
    max(0L, as.integer(n_parentalidade))
  } else if (is.logical(parentalidade)) {
    if (isTRUE(parentalidade)) 1L else 0L
  } else if (is.numeric(parentalidade) && !is.na(parentalidade)) {
    max(0L, as.integer(parentalidade))
  } else {
    0L
  }
  extra_parentalidade <- 2L * par_count
  extra_pcd <- if (isTRUE(pcd)) 2L else 0L
  extra_medica <- if (!is.na(licenca_medica_meses) && licenca_medica_meses > 0) {
    as.integer(ceiling(licenca_medica_meses / 12))
  } else {
    0L
  }

  total_years <- base_years + extra_parentalidade + extra_pcd + extra_medica
  pub_end_year <- if (isTRUE(include_ref_year)) as.integer(ref_year) else as.integer(ref_year - 1L)
  pub_start_year <- as.integer(pub_end_year - total_years + 1L)

  list(
    ref_year = as.integer(ref_year),
    total_years = total_years,
    pub_start_year = pub_start_year,
    pub_end_year = pub_end_year,
    extra_parentalidade = extra_parentalidade,
    extra_pcd = extra_pcd,
    extra_medica = extra_medica
  )
}

#' Avalia os artigos do Lattes contra o banco SQLite usando os scripts SQL
evaluate_credenciamento <- function(
    articles_df,
    db_path = "data/rankings.db",
    sql_eval_path = "sql/02_evaluate_articles.sql",
    sql_area_path = "sql/03_score_by_area.sql",
    sql_compare_path = "sql/04_compare_max_vs_specific_area.sql",
    window_info = compute_evaluation_window(),
    selected_article_ids = NULL
) {
  if (!file.exists(db_path)) {
    stop("Banco SQLite nao encontrado em: ", db_path)
  }

  in_window <- articles_df[
    articles_df$pub_year >= window_info$pub_start_year &
      articles_df$pub_year <= window_info$pub_end_year,
    ,
    drop = FALSE
  ]

  if (nrow(in_window) == 0) {
    return(list(
      window = window_info,
      sjr_window = c(NA_integer_, NA_integer_),
      articles_evaluated = data.frame(),
      top4_articles = data.frame(),
      area_scores = data.frame(),
      comparison_df = data.frame(),
      best_specific_area = NA_character_,
      best_specific_score = 0,
      area_diff = 0,
      total_score = 0,
      valid_count = 0L,
      aprovado = FALSE
    ))
  }

  con <- dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
  on.exit(dbDisconnect(con), add = TRUE)

  yr_bounds <- dbGetQuery(
    con,
    "SELECT MIN(ano) AS min_y, MAX(ano) AS max_y FROM rankings"
  )
  sjr_start <- max(yr_bounds$min_y, min(yr_bounds$max_y, window_info$pub_start_year))
  sjr_end <- min(yr_bounds$max_y, max(yr_bounds$min_y, window_info$pub_end_year))

  # Cria TEMP TABLE na conexao atual (isolada por sessao/usuario)
  dbExecute(con, "DROP TABLE IF EXISTS temp.lattes_articles_tmp")
  dbWriteTable(
    con,
    name = "lattes_articles_tmp",
    value = in_window[, c(
      "article_id", "article_title", "pub_year",
      "journal_title", "issn_raw", "issn_norm", "journal_norm", "doi"
    )],
    temporary = TRUE,
    overwrite = TRUE
  )

  eval_sql <- read_sql_file(sql_eval_path)
  area_sql <- read_sql_file(sql_area_path)

  evaluated <- dbGetQuery(
    con,
    eval_sql,
    params = list(sjr_start_year = sjr_start, sjr_end_year = sjr_end)
  )
  area_scores <- dbGetQuery(
    con,
    area_sql,
    params = list(sjr_start_year = sjr_start, sjr_end_year = sjr_end)
  )

  best_specific_area <- if (nrow(area_scores) > 0) area_scores$area[1] else NA_character_
  best_specific_score <- if (nrow(area_scores) > 0) area_scores$pontuacao_area[1] else 0

  comparison_df <- if (!is.na(best_specific_area) && file.exists(sql_compare_path)) {
    compare_sql <- read_sql_file(sql_compare_path)
    dbGetQuery(
      con,
      compare_sql,
      params = list(
        sjr_start_year = sjr_start,
        sjr_end_year = sjr_end,
        target_area = best_specific_area
      )
    )
  } else {
    data.frame()
  }

  evaluated$qualifies <- !is.na(evaluated$percentile) & evaluated$percentile >= 0.25
  evaluated$effective_points <- ifelse(evaluated$qualifies, evaluated$percentile, 0)

  # Seleciona os ate 4 artigos (automatico: 4 maiores elegiveis; ou selecao manual)
  evaluated$in_top4 <- FALSE
  if (!is.null(selected_article_ids) && length(selected_article_ids) > 0) {
    chosen <- head(unique(as.integer(selected_article_ids)), 4L)
    evaluated$in_top4 <- evaluated$article_id %in% chosen
  } else {
    eligible_idx <- which(evaluated$qualifies)
    if (length(eligible_idx) > 0) {
      ord <- eligible_idx[order(-evaluated$percentile[eligible_idx], -evaluated$SJR[eligible_idx])]
      top_idx <- head(ord, 4L)
      evaluated$in_top4[top_idx] <- TRUE
    }
  }

  evaluated$status_artigo <- ifelse(
    is.na(evaluated$percentile),
    "Desconsiderado (< 0,25 ou fora do SCImago)",
    ifelse(
      evaluated$in_top4 & evaluated$qualifies,
      "Contabilizado (Top 4)",
      ifelse(
        evaluated$qualifies,
        "Elegivel (fora do Top 4)",
        "Desconsiderado (< 0,25)"
      )
    )
  )

  top4_df <- evaluated[evaluated$in_top4, , drop = FALSE]
  total_score <- round(sum(top4_df$effective_points, na.rm = TRUE), 4)
  valid_count <- sum(evaluated$qualifies, na.rm = TRUE)
  aprovado <- total_score >= 1.25
  area_diff <- round(total_score - best_specific_score, 4)

  list(
    window = window_info,
    sjr_window = c(sjr_start, sjr_end),
    articles_evaluated = evaluated,
    top4_articles = top4_df,
    area_scores = area_scores,
    comparison_df = comparison_df,
    best_specific_area = best_specific_area,
    best_specific_score = best_specific_score,
    area_diff = area_diff,
    total_score = total_score,
    valid_count = valid_count,
    aprovado = aprovado
  )
}
