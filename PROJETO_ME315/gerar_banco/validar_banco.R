# =====================================================================
# validar_banco.R
# Roda as consultas de conferência do arquivo sql/validacao.sql e
# mostra cada resultado ao lado do que era esperado.
#
# Como rodar (depois de construir o banco):
#   source("scripts/validar_banco.R")
# =====================================================================

source(file.path("R", "banco_dados.R"), encoding = "UTF-8")

# Lê o arquivo e separa em blocos. Cada bloco começa numa linha "-- @".
linhas <- readLines(file.path("sql", "validacao.sql"), encoding = "UTF-8")
inicios <- grep("^-- @", linhas)                       # linhas onde começam os blocos
blocos <- Map(function(i, f) linhas[i:f], inicios, c(inicios[-1] - 1, length(linhas)))

con <- conectar_banco(somente_leitura = TRUE)
options(width = 140)   # deixa a saída mais larga para as tabelas caberem
for (b in blocos) {
  # a primeira linha do bloco tem: nome | descrição | resultado esperado
  cab <- trimws(strsplit(sub("^-- @", "", b[1]), "\\|")[[1]])
  # o resto do bloco é a consulta (sem comentários e sem o ";" final)
  sql <- paste(b[-1][!grepl("^\\s*--", b[-1])], collapse = "\n")
  sql <- sub(";\\s*$", "", trimws(sql))
  cat("\n==== ", cab[1], " — ", cab[2], "\n     esperado: ", cab[3], "\n", sep = "")
  print(DBI::dbGetQuery(con, sql), row.names = FALSE)
}
DBI::dbDisconnect(con)

