-- =====================================================================
-- 01_esquema.sql
-- Neste arquivo a gente cria a estrutura do banco: as tabelas, as
-- chaves e os índices. Ele é a versão melhorada das tabelas que já
-- tínhamos no teste1.Rmd (periodicos e periodico_issn).
--
-- ATENÇÃO: cada comando precisa terminar com ";" no final da linha,
-- porque é assim que a função executar_sql_arquivo() (em
-- R/banco_dados.R) sabe onde um comando acaba e o outro começa.
-- =====================================================================

-- Liga a checagem de chaves estrangeiras (no SQLite ela vem desligada).
PRAGMA foreign_keys = ON;

-- ---------------------------------------------------------------------
-- Tabela "rankings": guarda uma linha para cada CSV importado, ou seja,
-- para cada combinação de área e ano (ex.: Mathematics 2022).
-- Assim, se no futuro quisermos colocar as outras 25 áreas do SJR, é só
-- acrescentar linhas no arquivo config/rankings.csv. Não precisamos
-- mudar nenhuma tabela.
-- ---------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS rankings (
    id_ranking     INTEGER PRIMARY KEY,                       -- número de identificação do ranking
    area           TEXT    NOT NULL,                          -- área do SJR (ex.: Mathematics)
    ano            INTEGER NOT NULL CHECK (ano BETWEEN 1999 AND 2100),  -- ano do ranking
    arquivo        TEXT    NOT NULL,                          -- nome do CSV de onde veio
    source_table   TEXT    NOT NULL UNIQUE,                   -- nome da tabela bruta (raw_...) no banco
    linhas_csv     INTEGER,                                   -- quantas linhas o CSV tinha
    n_periodicos   INTEGER,                                   -- N da fórmula: quantos têm Rank válido
    importado_em   TEXT    NOT NULL DEFAULT (datetime('now')),-- quando foi importado
    UNIQUE (area, ano)                                        -- não deixa importar a mesma área/ano duas vezes
);

-- ---------------------------------------------------------------------
-- Tabela "revistas": um mesmo periódico aparece várias vezes nos CSVs
-- (uma vez em cada área e em cada ano). Aqui a gente junta todas essas
-- aparições em uma "revista" só. Duas aparições são da mesma revista
-- quando têm algum ISSN em comum (isso é feito no 05_consolidar).
-- O título NÃO é usado para juntar, porque existem revistas diferentes
-- com o mesmo nome.
-- ---------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS revistas (
    id_revista         INTEGER PRIMARY KEY,   -- número de identificação da revista
    titulo_referencia  TEXT NOT NULL,         -- título que vamos mostrar (o do ranking mais recente)
    sourceids          TEXT,                  -- Sourceid do Scimago, só para conferência
    n_ocorrencias      INTEGER NOT NULL       -- em quantos rankings a revista aparece
);

-- ---------------------------------------------------------------------
-- Tabela "periodicos": cada linha de cada CSV vira uma linha aqui.
-- Durante a importação entram todas as linhas. Depois de calcular N e
-- guardar os identificadores, ficam apenas as ocorrências elegíveis com SJR.
-- ---------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS periodicos (
    id_periodico  INTEGER PRIMARY KEY,                               -- identificação da linha
    id_ranking    INTEGER NOT NULL REFERENCES rankings(id_ranking),  -- de qual ranking (área/ano) veio
    id_revista    INTEGER REFERENCES revistas(id_revista),           -- a qual revista pertence (preenchido depois)
    rank          INTEGER CHECK (rank IS NULL OR rank >= 1),         -- posição no ranking
    title         TEXT,                                              -- título como está no CSV
    title_norm    TEXT,                 -- título "limpo" (sem acento, minúsculo), usado na busca por título
    sjr           REAL,                 -- valor SJR original usado na pontuação das ocorrências elegíveis
    sourceid      TEXT,                 -- código do periódico no Scimago, só para conferência
    source_table  TEXT    NOT NULL,     -- tabela bruta de onde a linha veio
    source_rowid  INTEGER NOT NULL,     -- número da linha na tabela bruta
    nota_rank     REAL CHECK (nota_rank IS NULL OR (nota_rank > 0 AND nota_rank <= 1)),  -- nota (N - R + 1) / N
    UNIQUE (source_table, source_rowid) -- garante que a mesma linha não é inserida duas vezes
);

-- ---------------------------------------------------------------------
-- Tabela "periodico_issn": como um periódico pode ter mais de um ISSN,
-- a gente guarda cada ISSN em uma linha separada. Os ISSNs já entram
-- padronizados: 8 caracteres, sem hífen e sem espaço (o último pode
-- ser X). O CHECK impede que entre um ISSN fora desse formato.
-- ---------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS periodico_issn (
    id_periodico  INTEGER NOT NULL REFERENCES periodicos(id_periodico) ON DELETE CASCADE,
    issn          TEXT    NOT NULL
                  CHECK (length(issn) = 8
                         AND issn GLOB '[0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9X]'),
    PRIMARY KEY (id_periodico, issn)   -- a mesma linha não pode ter o mesmo ISSN repetido
);

-- Índices: deixam as buscas mais rápidas. O mais importante é o do
-- ISSN, porque toda avaliação procura o periódico pelo ISSN.
CREATE INDEX IF NOT EXISTS idx_periodicos_ranking ON periodicos(id_ranking);
CREATE INDEX IF NOT EXISTS idx_periodicos_revista ON periodicos(id_revista);
CREATE INDEX IF NOT EXISTS idx_periodico_issn_issn ON periodico_issn(issn);

-- ---------------------------------------------------------------------
-- Tabela "log_importacao": aqui a gente anota os problemas encontrados
-- nos CSVs (ISSN inválido, Rank vazio, SJR vazio...). A importação não
-- para por causa deles; eles só ficam registrados para conferência.
-- ---------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS log_importacao (
    id_log        INTEGER PRIMARY KEY,
    id_ranking    INTEGER REFERENCES rankings(id_ranking),  -- em qual ranking aconteceu
    tipo          TEXT NOT NULL,                            -- tipo do problema
    detalhe       TEXT,                                     -- explicação ou exemplos
    quantidade    INTEGER NOT NULL DEFAULT 1                -- quantas linhas tiveram o problema
);
