-- =============================================================================
-- 02_evaluate_articles.sql
-- Cruza artigos do Lattes (TEMP TABLE lattes_articles_tmp) com o banco
-- rankings.db e retorna, para cada artigo, o maior percentil (nota_rank >= 0,25)
-- entre todas as areas e anos do periodo (:sjr_start_year a :sjr_end_year).
-- =============================================================================

WITH issn_matches AS (
    SELECT
        a.article_id,
        p.id_revista AS SourceId,
        v.titulo_referencia AS scimago_title,
        p.sjr AS SJR,
        r.ano AS sjr_year,
        r.area,
        ROUND(p.nota_rank, 6) AS percentile,
        CASE
            WHEN p.nota_rank >= 0.75 THEN 'Q1'
            WHEN p.nota_rank >= 0.50 THEN 'Q2'
            ELSE 'Q3'
        END AS quartile,
        'ISSN' AS match_type
    FROM lattes_articles_tmp a
    JOIN revista_issn ri
      ON a.issn_norm != ''
     AND ri.issn = a.issn_norm
    JOIN periodicos p
      ON p.id_revista = ri.id_revista
    JOIN rankings r
      ON r.id_ranking = p.id_ranking
     AND r.ano BETWEEN :sjr_start_year AND :sjr_end_year
    JOIN revistas v
      ON v.id_revista = p.id_revista
    WHERE p.nota_rank >= 0.25
      AND p.sjr IS NOT NULL
),
title_matches AS (
    SELECT
        a.article_id,
        p.id_revista AS SourceId,
        v.titulo_referencia AS scimago_title,
        p.sjr AS SJR,
        r.ano AS sjr_year,
        r.area,
        ROUND(p.nota_rank, 6) AS percentile,
        CASE
            WHEN p.nota_rank >= 0.75 THEN 'Q1'
            WHEN p.nota_rank >= 0.50 THEN 'Q2'
            ELSE 'Q3'
        END AS quartile,
        'Titulo' AS match_type
    FROM lattes_articles_tmp a
    JOIN revista_titulos rt
      ON a.journal_norm != ''
     AND rt.title_norm = a.journal_norm
    JOIN periodicos p
      ON p.id_revista = rt.id_revista
    JOIN rankings r
      ON r.id_ranking = p.id_ranking
     AND r.ano BETWEEN :sjr_start_year AND :sjr_end_year
    JOIN revistas v
      ON v.id_revista = p.id_revista
    WHERE p.nota_rank >= 0.25
      AND p.sjr IS NOT NULL
      AND NOT EXISTS (
          SELECT 1 FROM issn_matches im WHERE im.article_id = a.article_id
      )
),
all_matches AS (
    SELECT * FROM issn_matches
    UNION ALL
    SELECT * FROM title_matches
),
ranked_matches AS (
    SELECT
        *,
        ROW_NUMBER() OVER (
            PARTITION BY article_id
            ORDER BY percentile DESC, SJR DESC, sjr_year DESC, area ASC
        ) AS rn
    FROM all_matches
)
SELECT
    a.article_id,
    a.article_title,
    a.pub_year,
    a.journal_title,
    a.issn_raw,
    a.doi,
    rm.SourceId,
    rm.scimago_title,
    rm.SJR,
    rm.sjr_year,
    rm.area AS best_area,
    rm.percentile,
    rm.quartile,
    rm.match_type
FROM lattes_articles_tmp a
LEFT JOIN ranked_matches rm
  ON rm.article_id = a.article_id
 AND rm.rn = 1
ORDER BY COALESCE(rm.percentile, -1) DESC, a.pub_year DESC, a.article_id ASC;
