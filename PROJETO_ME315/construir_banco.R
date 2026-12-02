# =====================================================================
# construir_banco.R
# Este script gera o arquivo database/rankings.db a partir dos CSVs
# listados em config/rankings.csv.
#
# Como rodar (com o projeto aberto no RStudio):
#   source("scripts/construir_banco.R")
# ou pelo terminal, na pasta do projeto:
#   Rscript scripts/construir_banco.R
#
# O banco é sempre recriado do zero.
# Rodar de novo sempre que mudar algum CSV ou o config/rankings.csv.
# =====================================================================

# Confere se os pacotes necessários estão instalados
for (pkg in c("DBI", "RSQLite", "readr", "stringi")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Pacote '", pkg, "' não instalado. Rode: install.packages('", pkg, "')")
  }
}

# Carrega as funções (ficam na pasta R/)
for (arq in c("banco_dados.R", "tratamento_dados.R",
              "importacao_csv.R", "calculo_notas.R")) {
  source(file.path("R", arq), encoding = "UTF-8")
}

# Monta o banco e mostra quanto tempo levou
inicio <- Sys.time()
construir_banco()
message(sprintf("Concluído em %.1f s", as.numeric(Sys.time() - inicio, units = "secs")))

# Mostra um resumo de cada ranking para conferir
con <- conectar_banco(somente_leitura = TRUE)
print(resumo_rankings(con))
DBI::dbDisconnect(con)
