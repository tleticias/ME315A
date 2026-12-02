# =====================================================================
# calculo_notas.R
# Funções para consultar as notas dos periódicos no banco.
# O SJR final é o maior SJR entre as ocorrências elegíveis de 2022 a 2025. As consultas usam parâmetros ("?"), nunca colam valores
# no texto do SQL.
# =====================================================================

# Busca a nota definitiva a partir de um ou mais ISSNs.
# Aceita ISSN com hífen ou espaço, porque padroniza antes de procurar.
# Devolve uma linha por revista encontrada (ou nenhuma linha).
# Exemplo: consultar_nota_por_issn(con, "0304-4076")
consultar_nota_por_issn <- function(con, issns) {
  # separa e padroniza todos os ISSNs recebidos
  issns <- unique(stats::na.omit(normalizar_issn(unlist(lapply(issns, separar_issns)))))
  # se nenhum ISSN for válido, devolve uma tabela vazia com as colunas certas
  if (length(issns) == 0) {
    return(DBI::dbGetQuery(con, "SELECT * FROM nota_final_revista WHERE 0"))
  }
  # cria um "?" para cada ISSN: "?, ?, ?"
  marcadores <- paste(rep("?", length(issns)), collapse = ", ")
  DBI::dbGetQuery(con, paste0("
    SELECT n.* FROM nota_final_revista n
    WHERE n.id_revista IN (
      SELECT id_revista FROM revista_issn WHERE issn IN (", marcadores, ")
    )"),
    params = as.list(issns))
}

# Mostra as notas das ocorrências operacionais em ordem decrescente.
historico_revista <- function(con, id_revista) {
  DBI::dbGetQuery(con, "
    SELECT area, year AS ano, rank, n_periodicos, nota_rank, title, sjr
    FROM periodicos_detalhe
    WHERE id_revista = ?
    ORDER BY nota_rank DESC, year DESC",
    params = list(as.integer(id_revista)))
}

# Resumo por ranking com N, contagem elegível e contagem operacional.
# As exclusões elegíveis por falta de SJR vêm do log da construção.
# Serve para conferir o banco (e pode ser mostrado no app).
resumo_rankings <- function(con) {
  DBI::dbGetQuery(con, "
    SELECT r.area, r.ano, r.linhas_csv, r.n_periodicos,
           COUNT(p.id_periodico) + COALESCE(l.quantidade, 0) AS ocorrencias_elegiveis,
           COUNT(p.id_periodico) AS ocorrencias_operacionais,
           MIN(p.nota_rank) AS menor_nota, MAX(p.nota_rank) AS maior_nota,
           COALESCE(l.quantidade, 0) AS sjr_ausente_entre_elegiveis
    FROM rankings r
    LEFT JOIN periodicos p ON p.id_ranking = r.id_ranking
    LEFT JOIN (
      SELECT id_ranking, SUM(quantidade) AS quantidade
      FROM log_importacao
      WHERE tipo = 'elegivel_sem_sjr_excluido'
      GROUP BY id_ranking
    ) l ON l.id_ranking = r.id_ranking
    GROUP BY r.id_ranking
    ORDER BY r.area, r.ano")
}
