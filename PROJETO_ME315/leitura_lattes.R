# =====================================================================
# leitura_lattes.R
# Funções que pegam os artigos do currículo Lattes (arquivo XML) e
# criam os artigos digitados à mão.
#
# A leitura usa o pacote xml2.
# Pegamos só o que a avaliação precisa (título, ano, periódico, ISSN e
# DOI). Nome, CPF, endereço e outros dados pessoais não são lidos.
# =====================================================================

# Tamanho máximo aceito para o XML: 10 MB (um Lattes normal tem menos de 2 MB).
TAMANHO_MAXIMO_XML <- 10 * 1024^2

# Abre o arquivo XML com alguns cuidados de segurança:
# - recusa arquivo grande demais ou que não seja um currículo Lattes;
# - a opção NONET impede o XML de acessar a internet;
# - trata a codificação dos acentos: o Lattes original vem em
#   ISO-8859-1, mas se alguém abrir e salvar o arquivo em outro
#   programa ele pode virar UTF-8. Os dois casos funcionam.
ler_xml_lattes <- function(caminho) {
  if (!file.exists(caminho)) stop("Arquivo não encontrado.", call. = FALSE)
  if (file.size(caminho) > TAMANHO_MAXIMO_XML) {
    stop("O arquivo excede o limite de 10 MB.", call. = FALSE)
  }

  # lê o arquivo como bytes "crus" para depois decidir a codificação
  bytes <- readBin(caminho, "raw", file.size(caminho))
  bytes <- bytes[bytes != as.raw(0)]   # remove bytes nulos, se houver
  texto <- rawToChar(bytes)

  # confere se é mesmo um Lattes: tem que ter a tag CURRICULO-VITAE no começo.
  # useBytes = TRUE compara byte a byte, então funciona com qualquer codificação.
  inicio <- rawToChar(utils::head(bytes, 5000))
  if (!grepl("<CURRICULO-VITAE", inicio, fixed = TRUE, useBytes = TRUE)) {
    stop("O arquivo não parece ser um currículo Lattes em XML.", call. = FALSE)
  }

  if (validUTF8(texto)) {
    # o texto já está em UTF-8: corrige a declaração do arquivo para que
    # o xml2 não leia como se fosse ISO-8859-1 (isso estragaria os acentos)
    texto <- sub("encoding=\"[^\"]*\"", "encoding=\"UTF-8\"", texto)
    xml2::read_xml(texto, options = c("NONET", "NOBLANKS"))
  } else {
    # não é UTF-8: deixa o xml2 usar a codificação declarada (ISO-8859-1)
    xml2::read_xml(bytes, options = c("NONET", "NOBLANKS"))
  }
}

# Extrai os artigos publicados em periódicos (tag ARTIGO-PUBLICADO).
# Devolve uma tabela com uma linha por artigo, no mesmo formato da
# inserção manual, para os dois passarem pela mesma avaliação.
extrair_artigos_lattes <- function(caminho) {
  lattes <- ler_xml_lattes(caminho)
  # procura todas as tags ARTIGO-PUBLICADO, em qualquer lugar do XML
  artigos_xml <- xml2::xml_find_all(lattes, ".//ARTIGO-PUBLICADO")

  if (length(artigos_xml) == 0) return(artigos_vazio())

  # dentro de cada artigo, as informações ficam em duas tags:
  # DADOS-BASICOS-DO-ARTIGO (título, ano, DOI) e
  # DETALHAMENTO-DO-ARTIGO (periódico, ISSN)
  dados_basicos <- xml2::xml_find_first(artigos_xml, "./DADOS-BASICOS-DO-ARTIGO")
  detalhamento  <- xml2::xml_find_first(artigos_xml, "./DETALHAMENTO-DO-ARTIGO")

  # tira espaços das pontas e transforma texto vazio em NA
  limpar <- function(x) {
    x <- trimws(x)
    x[!is.na(x) & x == ""] <- NA_character_
    x
  }

  # monta a tabela lendo os atributos de cada tag
  artigos <- data.frame(
    titulo_artigo    = limpar(xml2::xml_attr(dados_basicos, "TITULO-DO-ARTIGO")),
    ano              = suppressWarnings(as.integer(xml2::xml_attr(dados_basicos, "ANO-DO-ARTIGO"))),
    titulo_periodico = limpar(xml2::xml_attr(detalhamento, "TITULO-DO-PERIODICO-OU-REVISTA")),
    issn_informado   = limpar(xml2::xml_attr(detalhamento, "ISSN")),
    doi              = limpar(xml2::xml_attr(dados_basicos, "DOI")),
    origem           = "lattes_xml",
    stringsAsFactors = FALSE
  )
  artigos$issn <- normalizar_issn(artigos$issn_informado)   # ISSN padronizado
  artigos[order(-artigos$ano, artigos$titulo_artigo), ]     # mais recentes primeiro
}

# Tabela de artigos vazia, com as mesmas colunas de extrair_artigos_lattes().
artigos_vazio <- function() {
  data.frame(titulo_artigo = character(), ano = integer(),
             titulo_periodico = character(), issn_informado = character(),
             doi = character(), origem = character(), issn = character(),
             stringsAsFactors = FALSE)
}

# Cria um artigo digitado pelo usuário, no mesmo formato do XML.
# Campos obrigatórios: título, ano, periódico e ISSN. O DOI é opcional.
# Se algum campo estiver errado, para e mostra uma mensagem explicando.
criar_artigo_manual <- function(titulo_artigo, ano, titulo_periodico,
                                issn, doi = NA_character_,
                                ano_maximo = as.integer(format(Sys.Date(), "%Y"))) {
  # vai juntando as mensagens de erro para mostrar todas de uma vez
  erros <- character()
  if (is.null(titulo_artigo) || !nzchar(trimws(titulo_artigo))) erros <- c(erros, "Informe o título do artigo.")
  ano <- suppressWarnings(as.integer(ano))
  if (length(ano) != 1 || is.na(ano) || ano < 1950 || ano > ano_maximo) {
    erros <- c(erros, paste0("Informe um ano entre 1950 e ", ano_maximo, "."))
  }
  if (is.null(titulo_periodico) || !nzchar(trimws(titulo_periodico))) erros <- c(erros, "Informe o nome do periódico.")
  issn_pad <- normalizar_issn(issn)
  if (length(issn_pad) != 1 || is.na(issn_pad)) {
    erros <- c(erros, "ISSN inválido. Use o formato 1234-5678 (o último dígito pode ser X).")
  }
  if (length(erros) > 0) stop(paste(erros, collapse = "\n"), call. = FALSE)

  # DOI vazio vira NA
  doi <- if (is.null(doi) || is.na(doi) || !nzchar(trimws(doi))) NA_character_ else trimws(doi)
  data.frame(titulo_artigo = trimws(titulo_artigo), ano = ano,
             titulo_periodico = trimws(titulo_periodico),
             issn_informado = trimws(issn), doi = doi, origem = "manual",
             issn = issn_pad, stringsAsFactors = FALSE)
}

# Mostra o que está faltando em cada artigo (usado na tela de
# conferência): ano ausente, ISSN ausente/inválido, periódico ausente.
# Devolve um texto por artigo ("" quando não falta nada).
pendencias_artigos <- function(artigos) {
  p <- character(nrow(artigos))
  # função auxiliar: junta a mensagem nas linhas onde a condição é verdadeira
  add <- function(cond, msg) p[cond] <<- ifelse(p[cond] == "", msg, paste(p[cond], msg, sep = "; "))
  add(is.na(artigos$ano), "ano ausente")
  add(is.na(artigos$issn), "ISSN ausente ou inválido")
  add(is.na(artigos$titulo_periodico), "periódico ausente")
  p
}
