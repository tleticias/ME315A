# =====================================================================
# avaliacao_artigos.R
# Funções da avaliação dos artigos. A ordem de uso é:
#   iniciar_sessao()     -> cria as tabelas temporárias do usuário
#   gravar_artigos()     -> guarda os artigos (do XML e/ou digitados)
#   buscar_por_titulo()  -> sugere revistas quando o ISSN não é achado
#   confirmar_revista()  -> guarda a revista escolhida pelo usuário
#   avaliar_artigos()    -> roda a consulta sql/08_avaliacao.sql
#   resumir_avaliacao()  -> calcula a pontuação final e o resultado
# =====================================================================

PONTUACAO_MINIMA <- 1.25   # pontuação que o docente precisa atingir

# Lê uma consulta SQL da pasta sql/, já sem as linhas de comentário,
# para usar com dbGetQuery().
ler_sql <- function(arquivo) {
  linhas <- readLines(caminho_projeto("sql", arquivo), encoding = "UTF-8", warn = FALSE)
  linhas <- linhas[!grepl("^\\s*--", linhas)]                  # tira os comentários
  sub(";\\s*$", "", trimws(paste(linhas, collapse = "\n")))    # tira o ";" do final
}

# Cria (ou recria vazias) as tabelas temporárias da sessão: artigos e licencas.
iniciar_sessao <- function(con) {
  executar_sql_arquivo(con, "07_sessao.sql")
}

# Guarda os artigos na tabela temporária, substituindo os que já estavam.
# Recebe a tabela no formato de extrair_artigos_lattes()/criar_artigo_manual().
gravar_artigos <- function(con, artigos) {
  DBI::dbExecute(con, "DELETE FROM temp.artigos")   # apaga os artigos anteriores
  if (nrow(artigos) == 0) return(invisible(0))
  # se a tabela já tiver revistas confirmadas pelo usuário, mantém;
  # se não, essa coluna fica vazia (NA)
  confirmada <- if ("id_revista_confirmada" %in% names(artigos)) {
    as.integer(artigos$id_revista_confirmada)
  } else {
    rep(NA_integer_, nrow(artigos))
  }
  # insere todos os artigos de uma vez; cada "?" recebe uma coluna
  DBI::dbExecute(con, "
    INSERT INTO temp.artigos (titulo_artigo, ano, titulo_periodico, issn,
                              issn_informado, doi, origem, id_revista_confirmada)
    VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(artigos$titulo_artigo, as.integer(artigos$ano),
                  artigos$titulo_periodico, artigos$issn, artigos$issn_informado,
                  artigos$doi, artigos$origem, confirmada))
}

# Guarda as licenças na tabela temporária (substitui as anteriores).
gravar_licencas <- function(con, licencas) {
  DBI::dbExecute(con, "DELETE FROM temp.licencas")
  licencas <- validar_licencas(licencas)
  if (nrow(licencas) == 0) return(invisible(0))
  DBI::dbExecute(con, "INSERT INTO temp.licencas (tipo, data_inicio, data_fim) VALUES (?, ?, ?)",
                 params = list(licencas$tipo, format(licencas$data_inicio),
                               format(licencas$data_fim)))
}

# Gera versões do título para comparar com os títulos do banco:
# o título inteiro, o título sem o que está entre parênteses
# (ex.: "(Print)", "(Impresso)") e o título sem o que vem depois de ":"
# ou " - ". Todas as versões já saem "limpas" (sem acento, minúsculas).
variacoes_titulo <- function(titulo) {
  v <- c(titulo,
         gsub("\\s*\\([^)]*\\)", "", titulo),     # sem parênteses
         sub("\\s*(:| - ).*$", "", titulo))       # sem subtítulo
  unique(stats::na.omit(normalizar_titulo(v)))
}

# Procura revistas pelo título quando o ISSN do artigo não foi achado.
# Não liga para maiúsculas, acentos e pontuação, e aceita pequenos erros
# de digitação. Para medir o quanto dois títulos são parecidos usamos a
# "distância de edição" (função adist do R): é o número de letras que
# precisamos trocar, apagar ou inserir para um título virar o outro.
# Dividimos pelo tamanho do título; até 0,15 (15%) consideramos parecido.
#
# IMPORTANTE: esta função nunca escolhe sozinha. Ela só devolve as
# opções, e o usuário confirma qual é a revista certa.
buscar_por_titulo <- function(con, titulo, tolerancia = 0.15, maximo = 5) {
  # tabela vazia com as colunas certas, para quando não achar nada
  vazio <- data.frame(id_revista = integer(), titulo = character(), issns = character(),
                      sjr_final = numeric(), melhor_area = character(),
                      melhor_ano = integer(), semelhanca = numeric())
  variacoes <- variacoes_titulo(titulo)
  if (length(variacoes) == 0 || maximo <= 0) return(vazio)

  # Se a diferença de tamanho já excede a tolerância, a distância de
  # edição também vai exceder. O SQLite elimina esses candidatos antes.
  stopifnot(length(tolerancia) == 1L, is.finite(tolerancia), tolerancia >= 0)
  tamanhos <- nchar(variacoes)
  titulos <- DBI::dbGetQuery(con, "
    SELECT id_revista, title_norm, tamanho FROM revista_titulos
    WHERE tamanho BETWEEN ? AND ?",
    params = list(floor(min(tamanhos) * (1 - tolerancia)),
                  if (tolerancia < 1) ceiling(max(tamanhos) / (1 - tolerancia)) else Inf))
  if (nrow(titulos) == 0) return(vazio)

  dist <- utils::adist(variacoes, titulos$title_norm)
  relativa <- apply(dist / outer(tamanhos, titulos$tamanho, pmax), 2, min)

  # fica só com os títulos parecidos o suficiente
  perto <- relativa <= tolerancia
  if (!any(perto)) return(vazio)

  # uma revista pode ter vários títulos: fica com a menor distância de
  # cada revista e pega as mais parecidas (no máximo 5)
  ids <- tapply(relativa[perto], titulos$id_revista[perto], min)
  ids <- sort(ids)
  # Empate na última sugestão também fica visível para confirmação.
  if (length(ids) > maximo) ids <- ids[ids <= ids[maximo]]

  # busca no banco os dados dessas revistas (nota, ISSNs...)
  marcadores <- paste(rep("?", length(ids)), collapse = ", ")
  cand <- DBI::dbGetQuery(con, paste0("
    SELECT id_revista, titulo, issns, sjr_final, melhor_area, melhor_ano
    FROM nota_final_revista WHERE id_revista IN (", marcadores, ")"),
    params = as.list(as.integer(names(ids))))
  # semelhança = 1 - distância (1 = títulos iguais)
  cand$semelhanca <- round(1 - as.numeric(ids[as.character(cand$id_revista)]), 3)
  cand[order(-cand$semelhanca, -cand$sjr_final), ]
}

# Guarda a revista que o usuário escolheu para um artigo.
# Para desfazer a escolha, use id_revista = NA.
confirmar_revista <- function(con, id_artigo, id_revista) {
  DBI::dbExecute(con, "UPDATE temp.artigos SET id_revista_confirmada = ? WHERE id_artigo = ?",
                 params = list(as.integer(id_revista), as.integer(id_artigo)))
}

# Roda a avaliação de todos os artigos da sessão.
# periodo: o resultado de calcular_periodo_avaliacao() (licencas.R)
# Devolve uma tabela com a situação, a nota e a posição de cada artigo.
avaliar_artigos <- function(con, periodo) {
  DBI::dbGetQuery(con, ler_sql("08_avaliacao.sql"),
                  params = list(ano_inicial = periodo$ano_inicial,
                                ano_final = periodo$ano_final))
}

# Artigos dentro do período cujo ISSN não foi achado no banco.
# São os que podem ser identificados pela busca por título.
artigos_sem_identificacao <- function(resultado) {
  resultado[resultado$situacao == "nao_identificado", , drop = FALSE]
}

# Calcula o parecer a partir dos artigos selecionados com SJR disponível.
resumir_avaliacao <- function(resultado, periodo) {
  validos <- resultado[resultado$situacao == "valido", , drop = FALSE]
  selecionados <- validos[validos$selecionado == 1, , drop = FALSE]
  sem_sjr <- resultado[resultado$situacao == "sem_sjr", , drop = FALSE]
  total <- sum(selecionados$sjr_final)
  contar <- function(s) sum(resultado$situacao == s)

  observacoes <- "A avaliação exclui ocorrências com nota normalizada pelo Rank inferior a 0,25."
  mensagens <- c(
    abaixo_minimo = "%d artigo(s) ficaram abaixo do corte de elegibilidade.",
    sem_rank_valido = "%d artigo(s) em periódicos identificados ficaram sem Rank válido.",
    nao_identificado = "%d artigo(s) do período não tiveram o periódico identificado.",
    sem_sjr = "%d artigo(s) ficaram fora da pontuação por falta de SJR em todas as ocorrências elegíveis do periódico."
  )
  for (situacao in names(mensagens)) {
    n <- contar(situacao)
    if (n > 0) observacoes <- c(observacoes, sprintf(mensagens[[situacao]], n))
  }
  if (contar("fora_periodo") > 0) {
    observacoes <- c(observacoes, sprintf(
      "%d artigo(s) fora do período de avaliação (%d–%d) ficaram de fora.",
      contar("fora_periodo"), periodo$ano_inicial, periodo$ano_final))
  }
  if (nrow(selecionados) > 4) {
    observacoes <- c(observacoes, sprintf(
      "A seleção inclui %d artigos devido a empate na quarta posição.", nrow(selecionados)))
  }

  list(
    artigos_avaliados = validos,
    artigos_selecionados = selecionados,
    artigos_sem_sjr = sem_sjr,
    areas_utilizadas = sort(unique(validos$melhor_area)),
    n_avaliados = nrow(validos),
    n_selecionados = nrow(selecionados),
    pontuacao_conhecida = total,
    pontuacao_total = total,
    pontuacao_minima = PONTUACAO_MINIMA,
    atingiu = total >= PONTUACAO_MINIMA - 1e-9,
    n_abaixo_minimo = contar("abaixo_minimo"),
    n_nao_identificados = contar("nao_identificado"),
    n_fora_periodo = contar("fora_periodo"),
    periodo = periodo,
    observacoes = observacoes
  )
}
