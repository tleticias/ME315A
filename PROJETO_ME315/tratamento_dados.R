# =====================================================================
# tratamento_dados.R
# Funções para padronizar ISSNs e títulos.
#
# Os ISSNs dos CSVs são padronizados no SQL (03_separar_issn.sql). Aqui
# fazemos a mesma padronização para os ISSNs que vêm do Lattes ou que o
# usuário digita. Assim a comparação é sempre entre valores no mesmo
# formato (ex.: "0033-5533" e "00335533" viram a mesma coisa).
# =====================================================================

# Formato de um ISSN válido: 7 dígitos e depois um dígito ou X.
PADRAO_ISSN <- "^[0-9]{7}[0-9X]$"

# Padroniza ISSNs: tira espaços e hífens e passa para maiúsculas.
# Se o resultado não tiver o formato de ISSN, devolve NA.
# Exemplo: normalizar_issn(" 8765-432x ") -> "8765432X"
normalizar_issn <- function(x) {
  x <- toupper(gsub("[[:space:]-]", "", as.character(x)))  # remove espaços e hífens
  x[!grepl(PADRAO_ISSN, x)] <- NA_character_               # o que não for ISSN vira NA
  x
}

# Separa uma célula que pode ter vários ISSNs e devolve só os válidos,
# já padronizados e sem repetir.
# Exemplo: separar_issns("1234-5678, 8765-4321") -> c("12345678", "87654321")
separar_issns <- function(celula) {
  if (length(celula) != 1 || is.na(celula)) return(character(0))
  partes <- unlist(strsplit(celula, "[,;/]"))   # aceita vírgula, ponto e vírgula ou barra
  partes <- normalizar_issn(partes)
  unique(partes[!is.na(partes)])
}

# "Limpa" um título para comparar títulos parecidos:
# tira acentos, passa para minúsculas, troca "&" por "and" e troca
# pontuação por espaço.
# Exemplo: "Revista Brasileira de Finanças (Impresso)"
#       -> "revista brasileira de financas impresso"
# Isso é feito no R porque o SQLite não tem função para tirar acentos.
normalizar_titulo <- function(x) {
  x <- as.character(x)
  x <- stringi::stri_trans_general(x, "Latin-ASCII")  # remove acentos (ç -> c, é -> e)
  x <- tolower(x)                                     # tudo minúsculo
  x <- gsub("&", " and ", x, fixed = TRUE)            # "&" vira "and"
  x <- gsub("[^a-z0-9]+", " ", x)                     # pontuação vira espaço
  x <- trimws(gsub("\\s+", " ", x))                   # tira espaços repetidos
  x[!is.na(x) & x == ""] <- NA_character_             # texto vazio vira NA
  x
}
