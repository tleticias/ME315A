-- A avaliação consulta o máximo já calculado no banco só de leitura.
-- A identificação por título é uma escolha do usuário e só entra
-- quando a busca pelo ISSN não encontrou a revista.
WITH identificados AS (
    SELECT a.*, COALESCE(i.id_revista, a.id_revista_confirmada) AS id_revista,
           CASE WHEN i.id_revista IS NOT NULL THEN 'ISSN'
                WHEN a.id_revista_confirmada IS NOT NULL THEN 'título (confirmado)' END
                AS forma_identificacao
    FROM temp.artigos a LEFT JOIN revista_issn i ON i.issn = a.issn
),
com_sjr AS (
    -- As chaves dos catálogos permitem consultar só as revistas dos
    -- artigos da sessão, sem percorrer a base para montar a view inteira.
    SELECT i.*, v.titulo_referencia AS titulo_sjr, p.sjr AS sjr_final,
           r.area AS melhor_area, r.ano AS melhor_ano, p.nota_rank AS nota_rank_origem,
           CASE
               WHEN i.ano IS NULL OR i.ano NOT BETWEEN :ano_inicial AND :ano_final
                   THEN 'fora_periodo'
               WHEN v.id_revista IS NULL THEN 'nao_identificado'
               WHEN COALESCE(e.tem_rank, 0) = 0 THEN 'sem_rank_valido'
               WHEN e.valido = 0 THEN 'abaixo_minimo'
               WHEN p.sjr IS NULL THEN 'sem_sjr'
               ELSE 'valido'
           END AS situacao
    FROM identificados i
    LEFT JOIN revistas v ON v.id_revista = i.id_revista
    LEFT JOIN revista_elegibilidade e ON e.id_revista = i.id_revista
    LEFT JOIN sjr_revista s ON s.id_revista = i.id_revista
    LEFT JOIN periodicos p ON p.id_periodico = s.id_periodico
    LEFT JOIN rankings r ON r.id_ranking = p.id_ranking
),
classificados AS (
    -- RANK dá a mesma posição a artigos com SJR igual. Ao selecionar
    -- até a posição 4, todos os empatados com o quarto entram.
    SELECT c.*, CASE WHEN situacao = 'valido' THEN
        RANK() OVER (PARTITION BY (situacao = 'valido') ORDER BY sjr_final DESC)
    END AS posicao
    FROM com_sjr c
)
SELECT id_artigo, titulo_artigo, ano, titulo_periodico, issn, issn_informado,
       doi, origem, id_revista, titulo_sjr, forma_identificacao,
       sjr_final, melhor_area, melhor_ano, nota_rank_origem, situacao, posicao,
       CASE WHEN posicao <= 4 THEN 1 ELSE 0 END AS selecionado
FROM classificados
ORDER BY CASE situacao WHEN 'valido' THEN 0 WHEN 'sem_sjr' THEN 1 ELSE 2 END,
         sjr_final DESC, ano DESC, titulo_artigo, id_artigo;
