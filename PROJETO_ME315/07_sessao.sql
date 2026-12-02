-- =====================================================================
-- 07_sessao.sql
-- Cria as tabelas que cada usuário usa durante a sua avaliação.
--
-- Elas são TEMPORÁRIAS (TEMP): ficam só na conexão daquele usuário e
-- são apagadas quando ele sai. Foi uma decisão do grupo: como o
-- currículo tem dados pessoais, nada dele fica gravado no banco.
-- =====================================================================

-- Apaga as tabelas, caso o usuário esteja começando uma nova avaliação.
DROP TABLE IF EXISTS temp.artigos;
DROP TABLE IF EXISTS temp.licencas;

-- Artigos que vieram do XML do Lattes ou que o usuário digitou.
CREATE TEMP TABLE artigos (
    id_artigo             INTEGER PRIMARY KEY,
    titulo_artigo         TEXT NOT NULL,
    ano                   INTEGER,   -- ano de publicação do artigo
    titulo_periodico      TEXT,
    issn                  TEXT,      -- ISSN padronizado (8 caracteres) ou NULL
    issn_informado        TEXT,      -- ISSN do jeito que veio (com hífen etc.)
    doi                   TEXT,
    origem                TEXT NOT NULL CHECK (origem IN ('lattes_xml', 'manual')),  -- de onde veio
    id_revista_confirmada INTEGER    -- preenchido só quando o usuário escolhe a
                                     -- revista na busca por título
);

-- Licenças informadas pelo docente.
CREATE TEMP TABLE licencas (
    id_licenca   INTEGER PRIMARY KEY,
    tipo         TEXT NOT NULL CHECK (tipo IN ('parentalidade', 'medica')),  -- só esses dois tipos
    data_inicio  TEXT NOT NULL,   -- data no formato AAAA-MM-DD
    data_fim     TEXT NOT NULL,
    CHECK (data_fim >= data_inicio)   -- o término não pode ser antes do início
);
