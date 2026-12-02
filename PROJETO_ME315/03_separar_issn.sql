-- =====================================================================
-- 03_separar_issn.sql
-- Também roda uma vez para cada CSV. No CSV, a coluna Issn muitas vezes
-- tem dois ISSNs na mesma célula, separados por vírgula
-- (ex.: "00335533, 15314650"). Aqui a gente separa cada um em uma linha
-- da tabela "periodico_issn".
--
-- A separação usa a mesma consulta recursiva (WITH RECURSIVE) que já
-- tínhamos no teste1.Rmd. A novidade é a padronização: tiramos espaços
-- e hífens, passamos para maiúsculas e descartamos o que não for um
-- ISSN válido (esses casos vão para o log).
-- =====================================================================

-- Tabela temporária para guardar os ISSNs já separados.
-- TEMP quer dizer que ela só existe enquanto a conexão estiver aberta.
CREATE TEMP TABLE IF NOT EXISTS tmp_issn_split (
    source_rowid INTEGER,   -- linha da tabela bruta
    issn         TEXT       -- um ISSN já separado e padronizado
);

-- Esvazia a tabela temporária (ela pode ter sobrado do CSV anterior).
DELETE FROM tmp_issn_split;

-- Separação dos ISSNs com consulta recursiva. Funciona assim:
--   * primeiro pega a célula inteira e coloca uma vírgula no final
--     ("A, B" vira "A, B,");
--   * a cada repetição, corta o pedaço antes da primeira vírgula (é um
--     ISSN) e guarda o resto para a próxima repetição;
--   * para quando não sobra mais nada.
INSERT INTO tmp_issn_split (source_rowid, issn)
WITH RECURSIVE issn_split (source_rowid, restante, issn_separado) AS (
    -- Ponto de partida: a célula inteira + vírgula no final.
    -- Se a célula for só "-", trata como vazia.
    SELECT
        rowid,
        TRIM(COALESCE(NULLIF(TRIM("Issn"), '-'), '')) || ',',
        NULL
    FROM {{source_table_id}}

    UNION ALL

    -- Repetição: separa o próximo ISSN do texto que sobrou.
    SELECT
        source_rowid,
        SUBSTR(restante, INSTR(restante, ',') + 1),           -- o que sobra depois da vírgula
        TRIM(SUBSTR(restante, 1, INSTR(restante, ',') - 1))   -- o ISSN antes da vírgula
    FROM issn_split
    WHERE restante <> ''
)
-- Padroniza: tira hífens e espaços e coloca em maiúsculas.
SELECT
    source_rowid,
    UPPER(REPLACE(REPLACE(REPLACE(REPLACE(REPLACE(issn_separado, '-', ''), ' ', ''), CHAR(9), ''), CHAR(10), ''), CHAR(13), ''))
FROM issn_split
WHERE issn_separado IS NOT NULL
  AND issn_separado <> '';

-- Grava na tabela definitiva só os ISSNs no formato certo
-- (7 dígitos + 1 dígito ou X). O JOIN liga cada ISSN à linha certa da
-- tabela "periodicos". INSERT OR IGNORE pula repetidos.
INSERT OR IGNORE INTO periodico_issn (id_periodico, issn)
SELECT p.id_periodico, s.issn
FROM tmp_issn_split s
JOIN periodicos p
  ON p.source_table = '{{source_table}}'
 AND p.source_rowid = s.source_rowid
WHERE length(s.issn) = 8
  AND s.issn GLOB '[0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9X]';

-- Anota no log os ISSNs que não estavam no formato certo
-- A contagem inclui todos os tokens inválidos.
INSERT INTO log_importacao (id_ranking, tipo, detalhe, quantidade)
SELECT :id_ranking, 'issn_invalido',
       'Tokens descartados por estarem fora do formato de ISSN', COUNT(*)
FROM tmp_issn_split
WHERE NOT (length(issn) = 8
           AND issn GLOB '[0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9X]')
HAVING COUNT(*) > 0;

-- Anota no log os periódicos que ficaram sem nenhum ISSN válido.
-- Esses só podem ser encontrados pela busca por título.
INSERT INTO log_importacao (id_ranking, tipo, detalhe, quantidade)
SELECT :id_ranking, 'sem_issn_valido',
       'Periódicos sem nenhum ISSN válido (só localizáveis pelo título)', COUNT(*)
FROM periodicos p
WHERE p.id_ranking = :id_ranking
  AND NOT EXISTS (SELECT 1 FROM periodico_issn pi WHERE pi.id_periodico = p.id_periodico)
HAVING COUNT(*) > 0;
