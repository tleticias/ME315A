# Mede o tempo de cada consulta em milissegundos, com o banco já aberto.
# O relatório só imprime tempos e não grava o currículo.
for (arq in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(arq, encoding = "UTF-8")
}

medir_consultas <- function(xml) {
  con <- conectar_banco(somente_leitura = TRUE)
  on.exit(DBI::dbDisconnect(con))
  iniciar_sessao(con)
  gravar_artigos(con, extrair_artigos_lattes(xml))
  periodo <- calcular_periodo_avaliacao()

  medir <- function(entrada, consulta, repeticoes) {
    invisible(lapply(entrada, consulta))  # abre as páginas do SQLite antes da medição
    ms <- replicate(repeticoes, system.time(invisible(lapply(entrada, consulta)))[["elapsed"]])
    mean(ms) * 1000 / length(entrada)
  }

  list(
    issn_ms = medir(c("0304-4076", "1872-6895", "0895-7177", "0000-0019"),
                   function(issn) consultar_nota_por_issn(con, issn), 5),
    titulo_ms = medir(c("Economia", "International Journal of Forecasting",
                       "Revista Brasileira de Finanças", "Revista Brasileir de Financas"),
                     function(titulo) buscar_por_titulo(con, titulo), 3),
    avaliacao_xml_ms = medir(list(periodo), function(p) avaliar_artigos(con, p), 5)
  )
}

print(medir_consultas(file.path("data", "curriculos", "curriculo_lattes_teste.xml")))
