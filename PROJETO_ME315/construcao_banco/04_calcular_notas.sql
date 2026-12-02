-- O N vem da importação: conta as linhas com Rank válido em cada área
-- e ano, incluindo as que têm SJR ausente. O filtro só acontece depois.
UPDATE periodicos
SET nota_rank = CASE WHEN rank BETWEEN 1 AND r.n_periodicos
                     THEN (r.n_periodicos - rank + 1.0) / r.n_periodicos END
FROM rankings r
WHERE r.id_ranking = periodicos.id_ranking;
