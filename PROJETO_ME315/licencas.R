# =====================================================================
# licencas.R
# Regras para ampliar o período de avaliação (Artigo Y do case, as
# anotações e as decisões do grupo). Cada regra está em uma função
# separada, para ficar fácil de testar e de mudar.
#
# Resumo das regras:
#   * Parentalidade (maternidade, paternidade, adoção): +2 anos por
#     licença (50% do período-base de 4 anos). É cumulativo: 1 licença
#     dá 6 anos, 2 licenças dão 8 anos. Os 2 anos são somados por
#     inteiro, não importa quanto tempo a licença durou.
#   * Médica: soma o tempo que a licença durou. Licenças que se
#     sobrepõem não são contadas duas vezes, e só conta a parte que cai
#     dentro do período-base.
#   * PcD (ou cônjuge/dependente com deficiência ou que precisa de
#     cuidados contínuos): +2 anos, total de até 6 anos.
#   * Ampliações de tipos diferentes são SOMADAS.
#   * Só contam as licenças que caem (pelo menos em parte) dentro do
#     período-base dos últimos 4 anos.
#   * O Lattes só informa o ANO do artigo. Então, se o período ampliado
#     começa no meio de um ano (ex.: julho de 2021), o ano inteiro entra.
#
# IMPORTANTE: ampliar o período só muda QUAIS artigos entram na conta.
# A nota de cada periódico continua sendo a maior entre 2022 e 2025.
# =====================================================================

# Tipos de licença aceitos (o nome da esquerda é o que fica gravado;
# o da direita é o texto que aparece para o usuário).
TIPOS_LICENCA <- c(parentalidade = "Licença parentalidade (maternidade, paternidade ou adoção)",
                   medica        = "Licença médica")

# Período-base: os 4 anos antes da solicitação.
# Nesta versão de teste consideramos a solicitação em 2026, então o
# período-base vai de 01/01/2022 a 31/12/2025.
periodo_base <- function(ano_final = 2025L, anos = 4L) {
  list(inicio = as.Date(sprintf("%d-01-01", ano_final - anos + 1L)),
       fim    = as.Date(sprintf("%d-12-31", ano_final)),
       anos   = anos)
}

# Confere a tabela de licenças (colunas tipo, data_inicio, data_fim):
# transforma as datas em Date e para com erro se algo estiver errado.
# Se não houver licenças, devolve uma tabela vazia.
validar_licencas <- function(licencas) {
  if (is.null(licencas) || nrow(licencas) == 0) {
    return(data.frame(tipo = character(), data_inicio = as.Date(character()),
                      data_fim = as.Date(character())))
  }
  licencas$data_inicio <- as.Date(licencas$data_inicio)
  licencas$data_fim    <- as.Date(licencas$data_fim)
  if (any(!licencas$tipo %in% names(TIPOS_LICENCA))) stop("Tipo de licença inválido.", call. = FALSE)
  if (anyNA(licencas$data_inicio) || anyNA(licencas$data_fim)) stop("Informe as datas de início e término.", call. = FALSE)
  if (any(licencas$data_fim < licencas$data_inicio)) {
    stop("A data de término não pode ser anterior à data de início.", call. = FALSE)
  }
  licencas
}

# Fica só com as licenças que encostam no período-base: começam antes
# do fim do período E terminam depois do começo dele.
licencas_no_periodo <- function(licencas, base = periodo_base()) {
  licencas <- validar_licencas(licencas)
  licencas[licencas$data_inicio <= base$fim & licencas$data_fim >= base$inicio, , drop = FALSE]
}

# Parentalidade: cada licença no período vale metade do período-base
# (4 anos * 12 meses / 2 = 24 meses), não importa quanto ela durou.
ampliacao_parentalidade_meses <- function(licencas, base = periodo_base()) {
  l <- licencas_no_periodo(licencas, base)
  n <- sum(l$tipo == "parentalidade")   # quantas licenças de parentalidade
  n * base$anos * 12 / 2
}

# Médica: conta quantos dias de licença médica caem dentro do
# período-base, sem contar duas vezes os dias em que licenças se sobrepõem.
ampliacao_medica_dias <- function(licencas, base = periodo_base()) {
  l <- licencas_no_periodo(licencas, base)
  l <- l[l$tipo == "medica", , drop = FALSE]
  if (nrow(l) == 0) return(0)

  # corta cada licença para ficar dentro do período-base
  # (ex.: uma licença que começou em 2021 passa a começar em 01/01/2022)
  ini <- pmax(l$data_inicio, base$inicio)
  fim <- pmin(l$data_fim, base$fim)
  # coloca em ordem de início
  ordem <- order(ini)
  ini <- ini[ordem]; fim <- fim[ordem]

  # junta as licenças que se sobrepõem (ou que são seguidas) e soma os dias.
  # "atual" é o bloco que estamos montando no momento.
  total <- 0
  atual_ini <- ini[1]; atual_fim <- fim[1]
  for (i in seq_along(ini)[-1]) {
    if (ini[i] <= atual_fim + 1) {
      # esta licença começa antes do bloco atual terminar: estica o bloco
      atual_fim <- max(atual_fim, fim[i])
    } else {
      # não encosta: soma os dias do bloco atual e começa um bloco novo
      total <- total + as.numeric(atual_fim - atual_ini) + 1
      atual_ini <- ini[i]; atual_fim <- fim[i]
    }
  }
  # soma o último bloco (o "+ 1" conta o primeiro e o último dia)
  total + as.numeric(atual_fim - atual_ini) + 1
}

# PcD ou dependente com cuidados contínuos: 24 meses (metade dos 4 anos).
ampliacao_pcd_meses <- function(pcd, base = periodo_base()) {
  if (isTRUE(pcd)) base$anos * 12 / 2 else 0
}

# Volta uma data alguns meses no tempo, usando só o R base.
# Exemplo: subtrair_meses(as.Date("2022-01-01"), 24) -> "2020-01-01"
subtrair_meses <- function(data, meses) {
  if (meses == 0) return(data)
  seq(data, by = paste0("-", meses, " months"), length.out = 2)[2]
}

# Escreve uma quantidade de dias de forma mais fácil de ler.
# Exemplo: formatar_dias(181) -> "181 dias (≈ 5,9 meses)"
formatar_dias <- function(dias) {
  meses <- round(dias / 30.4375, 1)   # 30,4375 = média de dias em um mês
  sprintf("%d dias (≈ %s meses)", as.integer(dias), format(meses, decimal.mark = ","))
}

# Função principal: calcula o período de avaliação final.
# licencas: tabela com tipo, data_inicio e data_fim
# pcd: TRUE se o docente é PcD ou tem cônjuge/dependente nessa condição
# Devolve uma lista com o período, os anos considerados e um resumo de
# cada ampliação (para mostrar no relatório).
calcular_periodo_avaliacao <- function(licencas = NULL, pcd = FALSE,
                                       base = periodo_base()) {
  licencas   <- validar_licencas(licencas)
  validas    <- licencas_no_periodo(licencas, base)
  ignoradas  <- nrow(licencas) - nrow(validas)   # licenças fora do período-base

  # calcula cada ampliação separadamente
  meses_par  <- ampliacao_parentalidade_meses(licencas, base)
  dias_med   <- ampliacao_medica_dias(licencas, base)
  meses_pcd  <- ampliacao_pcd_meses(pcd, base)

  # novo início = início do período-base - meses (parentalidade + PcD) - dias (médica)
  inicio <- subtrair_meses(base$inicio, meses_par + meses_pcd) - dias_med
  # o ano em que o período começa entra inteiro (decisão do grupo)
  ano_inicial <- as.integer(format(inicio, "%Y"))
  ano_final   <- as.integer(format(base$fim, "%Y"))

  # tabela com o resumo de cada tipo de ampliação
  detalhes <- data.frame(
    motivo = c("Licenças de parentalidade", "Licenças médicas", "PcD / cuidados especiais"),
    quantidade = c(sum(validas$tipo == "parentalidade"), sum(validas$tipo == "medica"),
                   as.integer(isTRUE(pcd))),
    ampliacao = c(sprintf("%d anos", as.integer(meses_par / 12)),
                  formatar_dias(dias_med),
                  sprintf("%d anos", as.integer(meses_pcd / 12))),
    stringsAsFactors = FALSE
  )

  list(
    base_inicio       = base$inicio,
    base_fim          = base$fim,
    inicio_ampliado   = inicio,
    ano_inicial       = ano_inicial,
    ano_final         = ano_final,
    ampliado          = inicio < base$inicio,   # TRUE se houve alguma ampliação
    meses_parentalidade = meses_par,
    dias_medica       = dias_med,
    meses_pcd         = meses_pcd,
    licencas_ignoradas = ignoradas,
    detalhes          = detalhes[detalhes$quantidade > 0, , drop = FALSE],  # só os motivos usados
    # frase pronta para mostrar ao usuário
    descricao = if (inicio < base$inicio) {
      sprintf("Período ampliado: artigos publicados de %d a %d (base %s–%s, ampliada para começar em %s).",
              ano_inicial, ano_final, format(base$inicio, "%Y"), format(base$fim, "%Y"),
              format(inicio, "%d/%m/%Y"))
    } else {
      sprintf("Período-base: artigos publicados de %d a %d.", ano_inicial, ano_final)
    }
  )
}
