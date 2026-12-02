-- Histórico operacional. source_rowid aponta para a linha de dados
-- (sem cabeçalho) do CSV identificado por rankings.arquivo.
CREATE VIEW periodicos_detalhe AS
SELECT p.id_periodico, p.id_revista, r.area, r.ano AS year, p.rank,
       r.n_periodicos, p.nota_rank, p.title, p.sjr, p.sourceid,
       p.source_table, p.source_rowid
FROM periodicos p JOIN rankings r USING (id_ranking);

-- Maior nota Rank por ISSN e área entre ocorrências operacionais.
CREATE VIEW nota_por_issn_area AS
SELECT i.issn AS issn_normalizado, r.area, MAX(p.nota_rank) AS nota_issn
FROM periodico_issn i
JOIN periodicos p USING (id_periodico)
JOIN rankings r USING (id_ranking)
GROUP BY i.issn, r.area;

-- Calcula uma vez o SJR que a avaliação consulta muitas vezes. Em caso
-- de SJR empatado, a origem exibida é a mais recente, com desempate
-- por área e linha de origem. SJR ausente não vira zero.
CREATE TABLE sjr_revista (
    id_revista INTEGER PRIMARY KEY REFERENCES revistas(id_revista),
    id_periodico INTEGER NOT NULL UNIQUE REFERENCES periodicos(id_periodico)
);

INSERT INTO sjr_revista
WITH ordenados AS (
    SELECT p.id_revista, p.id_periodico,
           ROW_NUMBER() OVER (
               PARTITION BY p.id_revista
               ORDER BY p.sjr DESC, r.ano DESC, r.area, p.id_periodico
           ) AS ordem
    FROM periodicos p JOIN rankings r USING (id_ranking)
    WHERE r.ano BETWEEN 2022 AND 2025
)
SELECT id_revista, id_periodico FROM ordenados WHERE ordem = 1;

CREATE VIEW nota_final_revista AS
SELECT v.id_revista, v.titulo_referencia AS titulo, p.sjr AS sjr_final,
       COALESCE(e.valido, 0) AS valido, COALESCE(e.tem_rank, 0) AS tem_rank,
       r.area AS melhor_area, r.ano AS melhor_ano,
       p.rank AS melhor_rank, r.n_periodicos AS melhor_n, p.nota_rank AS nota_rank_origem,
       (SELECT GROUP_CONCAT(issn) FROM revista_issn i WHERE i.id_revista = v.id_revista) AS issns,
       v.sourceids
FROM revistas v
LEFT JOIN revista_elegibilidade e USING (id_revista)
LEFT JOIN sjr_revista s USING (id_revista)
LEFT JOIN periodicos p USING (id_periodico)
LEFT JOIN rankings r USING (id_ranking);

CREATE VIEW nota_final_por_issn AS
SELECT i.issn, n.*
FROM revista_issn i JOIN nota_final_revista n USING (id_revista);
