# =====================================================================
# importacao_csv.R
# Funções que leem os CSVs do Scimago e montam o banco de rankings.
#
# O R só lê os arquivos e acha as colunas certas.
# Todo o resto (converter tipos, separar ISSNs, calcular as notas,
# juntar as revistas) é feito em SQL, nos arquivos da pasta sql/.
# =====================================================================

# Colunas que o CSV tem que ter. O nome do lado esquerdo é como vamos
# chamar a coluna; o do lado direito é como procuramos no CSV (em
# minúsculas, para não importar se está escrito "ISSN" ou "Issn").
COLUNAS_OBRIGATORIAS <- c(Rank = "rank", Title = "title",
                          Issn = "issn", SJR = "sjr")
# Coluna que usamos se existir, mas que pode faltar.
COLUNAS_OPCIONAIS    <- c(Sourceid = "sourceid")

# Lê o arquivo config/rankings.csv, que lista quais CSVs importar
# (colunas: area; ano; arquivo).
ler_manifesto <- function(arquivo = caminho_projeto("config", "rankings.csv")) {
  m <- readr::read_delim(arquivo, delim = ";", show_col_types = FALSE,
                         col_types = "cic", locale = readr::locale(encoding = "UTF-8"),
                         progress = FALSE)
  # confere se o arquivo tem as três colunas
  faltam <- setdiff(c("area", "ano", "arquivo"), names(m))
  if (length(faltam) > 0) stop("Manifesto sem colunas: ", paste(faltam, collapse = ", "))
  if (nrow(m) == 0 || anyNA(m[c("area", "ano", "arquivo")]) ||
      any(!nzchar(trimws(m$area)) | !nzchar(trimws(m$arquivo)))) {
    stop("Manifesto vazio ou com área, ano ou caminho ausente.", call. = FALSE)
  }
  # não deixa a mesma área e ano aparecerem duas vezes
  if (anyDuplicated(m[c("area", "ano")])) stop("Manifesto com área/ano repetidos.")
  m
}

# Cria o nome da tabela bruta no banco a partir da área e do ano.
# Exemplo: nome_tabela_bruta("Mathematics", 2022) -> "raw_mathematics_2022"
nome_tabela_bruta <- function(area, ano) {
  slug <- gsub("[^a-z0-9]+", "_", tolower(normalizar_titulo(area)))  # espaços e vírgulas viram "_"
  paste0("raw_", gsub("^_|_$", "", slug), "_", ano)
}

# Alguns CSVs têm a coluna "Publisher" duas vezes. Esta função
# remove as colunas repetidas: se as cópias são iguais, fica só uma; se
# são diferentes, fica a primeira e aparece um aviso.
remover_colunas_duplicadas <- function(dados) {
  nomes <- tolower(trimws(names(dados)))
  manter <- rep(TRUE, length(nomes))         # começa mantendo todas
  for (i in which(duplicated(nomes))) {      # para cada coluna repetida...
    primeira <- match(nomes[i], nomes)       # ...acha a primeira com o mesmo nome
    if (!identical(dados[[primeira]], dados[[i]])) {
      warning("Coluna '", names(dados)[i],
              "' aparece duplicada com conteúdo diferente; mantida a primeira.",
              call. = FALSE)
    }
    manter[i] <- FALSE                       # e marca a repetida para sair
  }
  dados[, manter, drop = FALSE]
}

# Lê um CSV e devolve só as colunas que usamos, com nomes
# padronizados: Rank, Sourceid, Title, Issn, SJR e TitleNorm (o título
# limpo, usado na busca por título).
# Todas as colunas são lidas como texto. Quem converte para número é o SQL.
ler_csv_ranking <- function(arquivo) {
  if (!file.exists(arquivo)) stop("Arquivo não encontrado: ", arquivo, call. = FALSE)

  # o Scimago separa as colunas com ";". Se o cabeçalho não tiver ";",
  # assume que o separador é ",".
  cabecalho <- readLines(arquivo, n = 1, encoding = "UTF-8", warn = FALSE)
  delim <- if (grepl(";", cabecalho, fixed = TRUE)) ";" else ","

  dados <- readr::read_delim(
    arquivo, delim = delim,
    col_types = readr::cols(.default = readr::col_character()),  # tudo como texto
    locale = readr::locale(encoding = "UTF-8"),                  # mantém os acentos
    na = character(),          # células vazias ficam "" (o SQL decide o que fazer)
    trim_ws = TRUE, name_repair = "minimal",   # "minimal" mantém nomes repetidos para tratarmos
    progress = FALSE, show_col_types = FALSE
  )
  # se alguma linha veio com problema (ex.: colunas a mais), avisa
  if (nrow(readr::problems(dados)) > 0) {
    stop(nrow(readr::problems(dados)), " linha(s) com problemas de leitura em ",
            basename(arquivo), call. = FALSE)
  }

  dados <- remover_colunas_duplicadas(dados)
  nomes_min <- tolower(trimws(names(dados)))   # nomes em minúsculas para procurar

  # se faltar alguma coluna obrigatória, para com uma mensagem clara
  faltam <- names(COLUNAS_OBRIGATORIAS)[!COLUNAS_OBRIGATORIAS %in% nomes_min]
  if (length(faltam) > 0) {
    stop("Colunas obrigatórias ausentes em ", basename(arquivo), ": ",
         paste(faltam, collapse = ", "), call. = FALSE)
  }

  # pega uma coluna pelo nome; se ela não existir, devolve tudo NA
  pegar <- function(chave) {
    j <- match(chave, nomes_min)
    if (is.na(j)) rep(NA_character_, nrow(dados)) else dados[[j]]
  }

  # monta a tabela só com as colunas que interessam (as outras são descartadas)
  saida <- data.frame(
    Rank     = pegar("rank"),
    Sourceid = pegar("sourceid"),
    Title    = pegar("title"),
    Issn     = pegar("issn"),
    SJR      = pegar("sjr"),
    stringsAsFactors = FALSE
  )
  saida$TitleNorm <- normalizar_titulo(saida$Title)
  saida
}

# Importa um CSV (uma área em um ano):
#   1. lê o CSV e grava como tabela bruta no banco (raw_...);
#   2. registra o ranking na tabela "rankings";
#   3. roda o SQL que passa os dados para "periodicos";
#   4. roda o SQL que separa os ISSNs.
importar_ranking <- function(con, area, ano, arquivo) {
  dados <- ler_csv_ranking(arquivo)
  if (nrow(dados) == 0) stop("Ranking vazio: ", arquivo, call. = FALSE)
  tabela <- nome_tabela_bruta(area, ano)

  # 1. grava a tabela bruta (overwrite = TRUE: pode rodar de novo sem erro)
  DBI::dbWriteTable(con, tabela, dados, overwrite = TRUE)

  # 2. registra o ranking (os valores vão como parâmetros :area, :ano...)
  DBI::dbExecute(
    con,
    "INSERT INTO rankings (area, ano, arquivo, source_table)
     VALUES (:area, :ano, :arquivo, :tabela)",
    params = list(area = area, ano = as.integer(ano),
                  arquivo = basename(arquivo), tabela = tabela)
  )
  # descobre o número (id) que o banco deu para esse ranking
  id <- DBI::dbGetQuery(con, "SELECT id_ranking FROM rankings WHERE source_table = ?",
                        params = list(tabela))$id_ranking

  # 3 e 4. roda os arquivos SQL, trocando o nome da tabela e o id
  ids <- list(source_table = tabela)
  executar_sql_arquivo(con, "02_inserir_periodicos.sql",
                       params = list(id_ranking = id), identificadores = ids)
  executar_sql_arquivo(con, "03_separar_issn.sql",
                       params = list(id_ranking = id), identificadores = ids)
  invisible(id)
}

# Confere se os Ranks de cada ranking vão de 1 até N, sem buracos.
# Registra lacunas, duplicidades ou ranks acima de N para conferência.
# As posições fora de 1..N ficam sem nota no cálculo em SQL.
validar_sequencia_rank <- function(con) {
  # para cada ranking: menor rank, maior rank e quantos ranks diferentes existem
  r <- DBI::dbGetQuery(con, "
    SELECT r.area, r.ano, r.n_periodicos,
           MIN(p.rank) AS menor, MAX(p.rank) AS maior,
           COUNT(DISTINCT p.rank) AS distintos,
           SUM(p.rank > r.n_periodicos) AS fora
    FROM rankings r
    JOIN periodicos p ON p.id_ranking = r.id_ranking
    WHERE p.rank IS NOT NULL
    GROUP BY r.id_ranking")
  registrar <- function(tipo, condicao, detalhe, quantidades = rep(1L, nrow(r))) {
    if (!any(condicao)) return(invisible(NULL))
    DBI::dbExecute(con, "
      INSERT INTO log_importacao (id_ranking, tipo, detalhe, quantidade)
      SELECT id_ranking, ?, ?, ? FROM rankings WHERE area = ? AND ano = ?",
      params = list(rep(tipo, sum(condicao)), rep(detalhe, sum(condicao)),
                    quantidades[condicao], r$area[condicao], r$ano[condicao]))
  }
  registrar("rank_acima_de_n", r$fora > 0, "Posições acima de N ficam sem nota", r$fora)
  registrar("sequencia_rank_irregular", r$menor != 1 | r$distintos != r$n_periodicos |
           r$maior != r$n_periodicos, "Ranking com posições ausentes, repetidas ou acima de N")
  invisible(r)
}

# Monta o banco de rankings inteiro, do zero, a partir do manifesto.
# Para não estragar o banco que já existe se der algum erro no meio,
# montamos tudo num arquivo temporário e só no final troca pelo banco
# de verdade. Por isso dá para rodar quantas vezes quiser.
construir_banco <- function(destino = caminho_banco_padrao(),
                            manifesto = ler_manifesto(),
                            raiz_csv = caminho_projeto(),
                            manter_tabelas_brutas = FALSE,
                            verbose = TRUE) {
  dir.create(dirname(destino), showWarnings = FALSE, recursive = TRUE)
  temporario <- tempfile(fileext = ".db", tmpdir = dirname(destino))
  # on.exit: se der erro, apaga o arquivo temporário e fecha a conexão
  on.exit(if (file.exists(temporario)) unlink(temporario), add = TRUE)

  con <- conectar_banco(temporario)
  on.exit(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con), add = TRUE, after = FALSE)

  # cria as tabelas
  executar_sql_arquivo(con, "01_esquema.sql")

  # dbWithTransaction: ou tudo dá certo, ou nada é gravado
  DBI::dbWithTransaction(con, {
    inicio_importacao <- proc.time()[["elapsed"]]
    # importa cada CSV listado no manifesto
    for (i in seq_len(nrow(manifesto))) {
      arq <- manifesto$arquivo[i]
      if (!file.exists(arq)) arq <- file.path(raiz_csv, arq)
      if (verbose) message("Importando ", manifesto$area[i], " ", manifesto$ano[i])
      importar_ranking(con, manifesto$area[i], manifesto$ano[i], arq)
      # As próximas etapas já trabalham com as tabelas tratadas.
      if (!manter_tabelas_brutas) {
        DBI::dbRemoveTable(con, nome_tabela_bruta(manifesto$area[i], manifesto$ano[i]))
      }
    }
    tempo_importacao <- proc.time()[["elapsed"]] - inicio_importacao
    validar_sequencia_rank(con)                          # confere os Ranks
    executar_sql_arquivo(con, "04_calcular_notas.sql")   # calcula as notas
    executar_sql_arquivo(con, "05_consolidar_revistas.sql")  # junta as revistas
    executar_sql_arquivo(con, "06_views.sql")            # cria as views

  })

  DBI::dbExecute(con, "ANALYZE")   # guarda estatísticas que deixam as consultas mais rápidas
  DBI::dbExecute(con, "VACUUM")    # compacta o arquivo do banco
  DBI::dbDisconnect(con)
  # A troca no mesmo diretório é atômica quando o sistema permite.
  # No Windows, pode ser preciso afastar o arquivo anterior primeiro.
  if (!suppressWarnings(file.rename(temporario, destino))) {
    anterior <- tempfile(tmpdir = dirname(destino), fileext = ".bak")
    if (!file.exists(destino) || !file.rename(destino, anterior)) {
      stop("Não foi possível publicar o banco em ", destino, call. = FALSE)
    }
    if (!file.rename(temporario, destino)) {
      if (!file.rename(anterior, destino)) {
        stop("Falha ao restaurar o banco anterior. Cópia disponível em ", anterior, call. = FALSE)
      }
      stop("Falha ao publicar o novo banco. O banco anterior foi restaurado.", call. = FALSE)
    }
    unlink(anterior)
  }
  if (verbose) {
    message(sprintf("Importação de %d CSVs e tratamento inicial: %.2f s",
                    nrow(manifesto), tempo_importacao))
    message("Banco gerado em ", destino)
  }
  invisible(destino)
}
