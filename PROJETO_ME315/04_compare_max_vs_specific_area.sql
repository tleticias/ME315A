-- =============================================================================
-- 04_compare_max_vs_specific_area.sql
-- Compara, artigo por artigo no banco rankings.db, o percentil maximo entre
-- todas as areas (regra geral) contra o percentil na area especifica de maior
-- pontuacao do docente (:target_area), mantendo apenas nota_rank >= 0,25.
-- =============================================================================

WITH issn_all AS (
    SELECT
        a.article_id,
        r.area,
        r.ano AS sjr_year,
        p.sjr AS SJR,
        ROUND(p.nota_rank, 6) AS percentile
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
),
title_all AS (
    SELECT
        a.article_id,
        r.area,
        r.ano AS sjr_year,
        p.sjr AS SJR,
        ROUND(p.nota_rank, 6) AS percentile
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
          SELECT 1 FROM issn_all ia WHERE ia.article_id = a.article_id
      )
),
combined AS (
    SELECT * FROM issn_all
    UNION ALL
    SELECT * FROM title_all
),
best_any AS (
    SELECT
        article_id,
        area AS best_any_area,
        percentile AS max_any_percentile,
        ROW_NUMBER() OVER (
            PARTITION BY article_id
            ORDER BY percentile DESC, SJR DESC, sjr_year DESC, area ASC
        ) AS rn
    FROM combined
),
best_specific AS (
    SELECT
        article_id,
        MAX(percentile) AS specific_area_percentile
    FROM combined
    WHERE area = :target_area
    GROUP BY article_id
)
SELECT
    a.article_id,
    a.pub_year,
    a.article_title,
    a.journal_title,
    ba.best_any_area,
    ROUND(ba.max_any_percentile, 4) AS max_any_percentile,
    :target_area AS specific_area,
    ROUND(COALESCE(bs.specific_area_percentile, 0), 4) AS specific_area_percentile,
    ROUND(COALESCE(ba.max_any_percentile, 0) - COALESCE(bs.specific_area_percentile, 0), 4) AS diferenca
FROM lattes_articles_tmp a
LEFT JOIN best_any ba
  ON ba.article_id = a.article_id
 AND ba.rn = 1
LEFT JOIN best_specific bs
  ON bs.article_id = a.article_id
WHERE ba.max_any_percentile IS NOT NULL
ORDER BY ba.max_any_percentile DESC, a.pub_year DESC;
