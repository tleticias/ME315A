# =====================================================================
# banco_dados.R
# Funções para conectar no SQLite e para rodar os arquivos .sql da
# pasta sql/.
#
# Todos os caminhos são relativos à pasta do projeto (nada de
# "C:/Users/..."), para o código funcionar em qualquer computador e
# também no servidor onde o app vai ficar hospedado.
# =====================================================================

# Monta um caminho a partir da pasta raiz do projeto.
# Exemplo: caminho_projeto("sql", "01_esquema.sql") -> "./sql/01_esquema.sql"
# Normalmente a raiz é o diretório de trabalho (o RStudio já abre o
# projeto nela). Se precisar, dá para mudar com options(me315.raiz = ...)
# ou com a variável de ambiente ME315_RAIZ.
caminho_projeto <- function(...) {
  raiz <- getOption("me315.raiz", Sys.getenv("ME315_RAIZ", "."))
  file.path(raiz, ...)
}

# Caminho do banco de rankings. Por padrão é database/rankings.db,
# mas pode ser trocado pela variável de ambiente ME315_BANCO.
caminho_banco_padrao <- function() {
  Sys.getenv("ME315_BANCO", caminho_projeto("database", "rankings.db"))
}

# Abre a conexão com o banco SQLite.
# - somente_leitura = TRUE é o que o app usa: o usuário consulta o
#   banco, mas não consegue alterar nada nele.
# - sempre liga a checagem de chaves estrangeiras (foreign_keys).
conectar_banco <- function(caminho = caminho_banco_padrao(),
                           somente_leitura = FALSE) {
  # se for só leitura e o arquivo não existir, avisa como gerar o banco
  if (somente_leitura && !file.exists(caminho)) {
    stop("Banco de rankings não encontrado em '", caminho,
         "'. Execute scripts/construir_banco.R.", call. = FALSE)
  }
  # escolhe o modo de abertura: só leitura (RO) ou leitura e escrita (RWC)
  flags <- if (somente_leitura) RSQLite::SQLITE_RO else RSQLite::SQLITE_RWC
  con <- DBI::dbConnect(RSQLite::SQLite(), caminho, flags = flags)
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
  con
}

# Recebe o texto de um arquivo .sql e separa em comandos individuais,
# porque o DBI só executa um comando por vez.
# - primeiro tira as linhas de comentário (as que começam com "--");
# - depois corta o texto em cada ";" que esteja no fim de uma linha.
dividir_comandos_sql <- function(texto) {
  linhas <- unlist(strsplit(texto, "\r?\n"))          # quebra o texto em linhas
  linhas <- linhas[!grepl("^\\s*--", linhas)]         # remove as linhas de comentário
  texto <- paste(linhas, collapse = "\n")             # junta de volta
  comandos <- unlist(strsplit(texto, ";[ \t]*(\n|$)"))  # corta nos ";" de fim de linha
  comandos <- trimws(comandos)                        # tira espaços das pontas
  comandos[nzchar(comandos)]                          # descarta pedaços vazios
}

# Executa um arquivo .sql da pasta sql/.
#
# identificadores: lista com nomes de tabela para trocar nos marcadores
#   do arquivo. Exemplo: list(source_table = "raw_mathematics_2022")
#   troca {{source_table}} por raw_mathematics_2022 e
#   {{source_table_id}} pelo mesmo nome entre aspas (forma segura de
#   escrever nome de tabela no SQL).
# params: lista com os valores dos parâmetros escritos como :nome no SQL.
#   Exemplo: list(id_ranking = 3). Os valores são passados como
#   parâmetros, nunca colados no texto do SQL (isso evita SQL injection).
executar_sql_arquivo <- function(con, arquivo, params = list(),
                                 identificadores = list()) {
  # aceita tanto um caminho completo quanto só o nome do arquivo em sql/
  caminho <- if (file.exists(arquivo)) arquivo else caminho_projeto("sql", arquivo)
  texto <- paste(readLines(caminho, encoding = "UTF-8", warn = FALSE),
                 collapse = "\n")

  # troca os marcadores {{...}} pelos nomes de tabela
  for (nome in names(identificadores)) {
    valor <- identificadores[[nome]]
    # por segurança, só aceita nomes com letras, números e "_"
    if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", valor)) {
      stop("Nome de tabela inválido: ", valor, call. = FALSE)
    }
    texto <- gsub(paste0("{{", nome, "_id}}"),
                  as.character(DBI::dbQuoteIdentifier(con, valor)),
                  texto, fixed = TRUE)
    texto <- gsub(paste0("{{", nome, "}}"), valor, texto, fixed = TRUE)
  }
  # se sobrou algum marcador sem trocar, é erro de programação: para aqui
  if (grepl("{{", texto, fixed = TRUE)) {
    stop("Marcador não substituído em ", basename(caminho), call. = FALSE)
  }

  # roda os comandos um por um
  for (comando in dividir_comandos_sql(texto)) {
    # descobre quais parâmetros (:nome) este comando usa
    usados <- unique(regmatches(
      comando, gregexpr(":[A-Za-z_][A-Za-z0-9_]*", comando)
    )[[1]])
    usados <- sub("^:", "", usados)
    if (length(usados) > 0) {
      # confere se recebemos todos os parâmetros necessários
      faltando <- setdiff(usados, names(params))
      if (length(faltando) > 0) {
        stop("Parâmetro ausente em ", basename(caminho), ": ",
             paste(faltando, collapse = ", "), call. = FALSE)
      }
      # passa só os parâmetros que este comando usa
      DBI::dbExecute(con, comando, params = params[usados])
    } else {
      DBI::dbExecute(con, comando)
    }
  }
  invisible(TRUE)
}
