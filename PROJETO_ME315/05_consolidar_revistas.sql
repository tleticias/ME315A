-- A consolidação usa os ISSNs de todos os CSVs antes de filtrar o Rank.
-- Assim, uma ocorrência abaixo do corte ainda pode ligar dois ISSNs da
-- mesma revista. Os títulos servem para busca, nunca para juntar revistas.
CREATE TEMP TABLE tmp_issn_componente AS
WITH RECURSIVE
    pares AS (
        SELECT DISTINCT a.issn AS origem, b.issn AS destino
        FROM periodico_issn a
        JOIN periodico_issn b USING (id_periodico)
        WHERE a.issn <> b.issn
    ),
    alcance(origem, destino) AS (
        SELECT issn, issn FROM periodico_issn
        UNION
        SELECT alcance.origem, pares.destino
        FROM alcance JOIN pares ON pares.origem = alcance.destino
    )
SELECT origem AS issn, MIN(destino) AS grupo FROM alcance GROUP BY origem;

CREATE UNIQUE INDEX temp.idx_tmp_issn ON tmp_issn_componente(issn);

-- A recursão percorre identificadores, evitando ligar entre si todas
-- as ocorrências de um ISSN repetido. Agora cada grupo ganha um id.
CREATE TEMP TABLE tmp_revista_por_issn AS
SELECT c.grupo, MIN(i.id_periodico) AS id_revista
FROM periodico_issn i JOIN tmp_issn_componente c USING (issn)
GROUP BY c.grupo;

CREATE UNIQUE INDEX temp.idx_tmp_revista_grupo ON tmp_revista_por_issn(grupo);

CREATE TEMP TABLE tmp_revista_por_ocorrencia (
    id_periodico INTEGER PRIMARY KEY,
    id_revista INTEGER NOT NULL
);

INSERT INTO tmp_revista_por_ocorrencia
SELECT i.id_periodico, v.id_revista
FROM periodico_issn i
JOIN tmp_issn_componente c USING (issn)
JOIN tmp_revista_por_issn v USING (grupo)
GROUP BY i.id_periodico;

-- O Sourceid só auxilia nas linhas sem ISSN. Ele pode ligar a linha
-- a um grupo existente ou reunir linhas sem ISSN com o mesmo código.
-- Se o código aponta para vários grupos com ISSN, deixa a linha isolada.
CREATE TEMP TABLE tmp_sourceid AS
SELECT p.sourceid, COALESCE(MIN(v.id_revista), MIN(p.id_periodico)) AS id_revista
FROM periodicos p LEFT JOIN tmp_revista_por_ocorrencia v USING (id_periodico)
WHERE p.sourceid IS NOT NULL
GROUP BY p.sourceid HAVING COUNT(DISTINCT v.id_revista) <= 1;

CREATE UNIQUE INDEX temp.idx_tmp_sourceid ON tmp_sourceid(sourceid);

INSERT INTO tmp_revista_por_ocorrencia
SELECT p.id_periodico, COALESCE(s.id_revista, p.id_periodico)
FROM periodicos p LEFT JOIN tmp_sourceid s USING (sourceid)
WHERE NOT EXISTS (SELECT 1 FROM tmp_revista_por_ocorrencia v
                  WHERE v.id_periodico = p.id_periodico);

-- O título mais recente representa a revista. As variantes que
-- aparecem nos CSVs continuam no catálogo de busca por título.
INSERT INTO revistas (id_revista, titulo_referencia, sourceids, n_ocorrencias)
WITH titulos AS (
    SELECT v.id_revista, p.title, p.sourceid,
           FIRST_VALUE(p.title) OVER (
               PARTITION BY v.id_revista
               ORDER BY p.title IS NULL, r.ano DESC, p.rank IS NULL, p.rank, p.id_periodico
           ) AS referencia
    FROM periodicos p
    JOIN tmp_revista_por_ocorrencia v USING (id_periodico)
    JOIN rankings r USING (id_ranking)
)
SELECT id_revista, COALESCE(MAX(referencia), 'Periódico sem título'),
       GROUP_CONCAT(DISTINCT sourceid), COUNT(*)
FROM titulos GROUP BY id_revista;

UPDATE periodicos
SET id_revista = v.id_revista
FROM tmp_revista_por_ocorrencia v
WHERE v.id_periodico = periodicos.id_periodico;

CREATE TABLE revista_issn (
    issn TEXT PRIMARY KEY,
    id_revista INTEGER NOT NULL REFERENCES revistas(id_revista)
) WITHOUT ROWID;

INSERT INTO revista_issn
SELECT c.issn, v.id_revista
FROM tmp_issn_componente c JOIN tmp_revista_por_issn v USING (grupo);

CREATE INDEX idx_revista_issn_revista ON revista_issn(id_revista, issn);

CREATE TABLE revista_titulos (
    id_revista INTEGER NOT NULL REFERENCES revistas(id_revista),
    title_norm TEXT NOT NULL,
    tamanho INTEGER NOT NULL,
    PRIMARY KEY (id_revista, title_norm)
) WITHOUT ROWID;

INSERT INTO revista_titulos
SELECT DISTINCT id_revista, title_norm, LENGTH(title_norm)
FROM periodicos WHERE title_norm IS NOT NULL;

-- Comprimento limita a busca aproximada antes da distância de edição:
-- a diferença entre comprimentos já é um limite inferior da distância.
CREATE INDEX idx_revista_titulos_tamanho ON revista_titulos(tamanho, id_revista, title_norm);

-- Guarda o estado de identificação do periódico mesmo quando não sobra
-- nenhuma ocorrência operacional para ele depois do corte.
CREATE TABLE revista_elegibilidade (
    id_revista INTEGER PRIMARY KEY REFERENCES revistas(id_revista),
    tem_rank INTEGER NOT NULL,
    valido INTEGER NOT NULL
);

INSERT INTO revista_elegibilidade
SELECT p.id_revista,
       MAX(p.nota_rank IS NOT NULL),
       MAX(COALESCE(p.nota_rank >= 0.25, 0))
FROM periodicos p JOIN rankings r USING (id_ranking)
WHERE r.ano BETWEEN 2022 AND 2025
GROUP BY p.id_revista;

-- Registra quantas ocorrências passaram pelo Rank e saem por falta de
-- SJR. N e nota_rank já foram calculados usando o ranking de origem.
INSERT INTO log_importacao (id_ranking, tipo, detalhe, quantidade)
SELECT id_ranking, 'elegivel_sem_sjr_excluido',
       'Ocorrências elegíveis removidas do histórico operacional por falta de SJR',
       COUNT(*)
FROM periodicos
WHERE nota_rank >= 0.25 AND sjr IS NULL
GROUP BY id_ranking;

-- O filtro é por ocorrência. O catálogo conserva os identificadores
-- para reconhecer o periódico mesmo quando o histórico fica vazio.
DELETE FROM periodicos
WHERE sjr IS NULL OR nota_rank IS NULL OR nota_rank < 0.25;
