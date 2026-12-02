-- =====================================================================
-- 02_inserir_periodicos.sql
-- Este arquivo roda uma vez para cada CSV. Ele pega a tabela bruta
-- (a cópia do CSV que o R gravou no banco) e passa os dados para a
-- tabela "periodicos", já convertendo os tipos.
--
-- {{source_table}} e {{source_table_id}} são "marcadores": o R troca
-- eles pelo nome da tabela bruta antes de executar (ex.:
-- raw_mathematics_2022). :id_ranking é um parâmetro que o R também
-- preenche com o número do ranking.
--
-- Correções em relação ao teste1.Rmd:
--   * se o Rank tiver texto inválido, ele vira NULL (antes virava 0);
--   * o SJR do Scimago usa vírgula ("36,730"). Antes o CAST gravava 36,
--     agora a gente troca a vírgula por ponto antes de converter.
-- =====================================================================

-- Passo 1: copia as linhas da tabela bruta para "periodicos".
INSERT INTO periodicos (
    id_ranking, rank, title, title_norm, sjr, sourceid,
    source_table, source_rowid
)
SELECT
    :id_ranking,
    -- Rank: só converte para número se o texto tiver apenas dígitos
    -- e for maior ou igual a 1. Se não, fica NULL (sem rank).
    CASE
        WHEN TRIM("Rank") <> '' AND TRIM("Rank") NOT GLOB '*[^0-9]*'
             AND CAST(TRIM("Rank") AS INTEGER) >= 1
        THEN CAST(TRIM("Rank") AS INTEGER)
    END,
    -- Título: tira espaços das pontas; texto vazio vira NULL.
    NULLIF(TRIM("Title"), ''),
    NULLIF(TRIM("TitleNorm"), ''),
    -- SJR: aceita somente dígitos e um separador decimal quando presente.
    -- Se estiver vazio, fica NULL (isso não atrapalha a nota).
    CASE
        WHEN TRIM("SJR") GLOB '[0-9]*'
         AND TRIM("SJR") NOT GLOB '*[^0-9.,]*'
         AND LENGTH(TRIM("SJR")) - LENGTH(REPLACE(REPLACE(TRIM("SJR"), ',', ''), '.', '')) <= 1
         AND TRIM("SJR") GLOB '*[0-9]' 
        THEN CAST(REPLACE(TRIM("SJR"), ',', '.') AS REAL)
    END,
    NULLIF(TRIM("Sourceid"), ''),
    '{{source_table}}',   -- nome da tabela de origem
    rowid                 -- número da linha na tabela de origem
FROM {{source_table_id}};

-- Passo 2: conta o N deste ranking (quantos periódicos têm Rank válido)
-- e quantas linhas o CSV tinha, e guarda na tabela "rankings".
UPDATE rankings
SET n_periodicos = (
        SELECT COUNT(*) FROM periodicos
        WHERE id_ranking = :id_ranking AND rank IS NOT NULL
    ),
    linhas_csv = (SELECT COUNT(*) FROM {{source_table_id}})
WHERE id_ranking = :id_ranking;

-- Passo 3: se existir alguma linha sem Rank, anota no log.
-- (O HAVING faz o INSERT só acontecer se a contagem for maior que 0.)
INSERT INTO log_importacao (id_ranking, tipo, detalhe, quantidade)
SELECT :id_ranking, 'rank_ausente_ou_invalido',
       'Registros sem Rank válido não recebem nota', COUNT(*)
FROM periodicos
WHERE id_ranking = :id_ranking AND rank IS NULL
HAVING COUNT(*) > 0;

-- Passo 4: anota no log quantas linhas estão sem SJR.
INSERT INTO log_importacao (id_ranking, tipo, detalhe, quantidade)
SELECT :id_ranking, 'sjr_ausente_ou_invalido',
       'SJR ausente ou inválido (não afeta N nem a elegibilidade)', COUNT(*)
FROM periodicos
WHERE id_ranking = :id_ranking AND sjr IS NULL
HAVING COUNT(*) > 0;
