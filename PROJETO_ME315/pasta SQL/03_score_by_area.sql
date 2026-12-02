-- =============================================================================
-- 03_score_by_area.sql
-- Calcula a pontuacao de credenciamento dentro de cada area no banco
-- rankings.db, considerando apenas periodicos com nota_rank >= 0,25 ao longo
-- dos anos (:sjr_start_year a :sjr_end_year), respeitando o limite de ate
-- 4 artigos.
-- =============================================================================

WITH issn_matches AS (
    SELECT
        a.article_id,
        r.area,
        MAX(ROUND(p.nota_rank, 6)) AS area_percentile,
        MAX(p.sjr) AS area_max_sjr
    FROM lattes_articles_tmp a
    JOIN revista_issn ri
      ON a.issn_norm != ''
     AND ri.issn = a.issn_norm
    JOIN periodicos p
      ON p.id_revista = ri.id_revista
    JOIN rankings r
      ON r.id_ranking = p.id_ranking
     AND r.ano BETWEEN :sjr_start_year AND :sjr_end_year
    WHERE p.nota_rank >= 0.25
      AND p.sjr IS NOT NULL
    GROUP BY a.article_id, r.area
),
title_matches AS (
    SELECT
        a.article_id,
        r.area,
        MAX(ROUND(p.nota_rank, 6)) AS area_percentile,
        MAX(p.sjr) AS area_max_sjr
    FROM lattes_articles_tmp a
    JOIN revista_titulos rt
      ON a.journal_norm != ''
     AND rt.title_norm = a.journal_norm
    JOIN periodicos p
      ON p.id_revista = rt.id_revista
    JOIN rankings r
      ON r.id_ranking = p.id_ranking
     AND r.ano BETWEEN :sjr_start_year AND :sjr_end_year
    WHERE p.nota_rank >= 0.25
      AND p.sjr IS NOT NULL
      AND NOT EXISTS (
          SELECT 1 FROM issn_matches im WHERE im.article_id = a.article_id
      )
    GROUP BY a.article_id, r.area
),
area_article_best AS (
    SELECT * FROM issn_matches
    UNION ALL
    SELECT * FROM title_matches
),
ranked_per_area AS (
    SELECT
        area,
        article_id,
        area_percentile,
        area_max_sjr,
        ROW_NUMBER() OVER (
            PARTITION BY area
            ORDER BY area_percentile DESC, area_max_sjr DESC, article_id ASC
        ) AS rn
    FROM area_article_best
)
SELECT
    area,
    COUNT(*) AS total_artigos_na_area,
    SUM(CASE WHEN area_percentile >= 0.25 THEN 1 ELSE 0 END) AS artigos_validos,
    ROUND(
        SUM(CASE WHEN rn <= 4 AND area_percentile >= 0.25 THEN area_percentile ELSE 0 END),
        4
    ) AS pontuacao_area,
    ROUND(MAX(area_percentile), 4) AS maior_percentil_artigo,
    CASE
        WHEN SUM(CASE WHEN rn <= 4 AND area_percentile >= 0.25 THEN area_percentile ELSE 0 END) >= 1.25
        THEN 'Apto para credenciamento'
        ELSE 'Não apto para credenciamento'
    END AS status_area
FROM ranked_per_area
GROUP BY area
ORDER BY pontuacao_area DESC, maior_percentil_artigo DESC, area ASC;
