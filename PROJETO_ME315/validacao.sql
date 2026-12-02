-- Cada bloco imprime um resultado no script scripts/validar_banco.R.
-- Para comparar linha a linha com os CSVs, execute tests/testes.R.

-- @total_registros | Registros por área e ano | cada combinação do manifesto, com N, total operacional e exclusões por falta de SJR
SELECT r.area, r.ano, r.linhas_csv, r.n_periodicos AS N,
       COUNT(p.id_periodico) AS operacionais,
       COALESCE(l.excluidas, 0) AS elegiveis_sem_sjr
FROM rankings r LEFT JOIN periodicos p USING (id_ranking)
LEFT JOIN (
    SELECT id_ranking, SUM(quantidade) AS excluidas
    FROM log_importacao WHERE tipo = 'elegivel_sem_sjr_excluido'
    GROUP BY id_ranking
) l USING (id_ranking)
GROUP BY r.id_ranking ORDER BY r.area, r.ano;

-- @log_importacao | Inconsistências de origem | lista para conferência
SELECT r.area, r.ano, l.tipo, l.quantidade, l.detalhe
FROM log_importacao l JOIN rankings r USING (id_ranking)
ORDER BY l.tipo, r.area, r.ano;

-- @integridade | Chaves estrangeiras quebradas | nenhuma linha
PRAGMA foreign_key_check;

-- @formula_rank | Fórmula, corte de Rank e presença de SJR | zero irregularidades
SELECT COUNT(*) AS irregularidades FROM periodicos_detalhe
WHERE sjr IS NULL OR nota_rank IS NULL OR nota_rank < 0.25
   OR ABS(nota_rank - (n_periodicos - rank + 1.0) / n_periodicos) > 1e-12;

-- @maior_sjr | SJR final comparado com MAX do histórico elegível | zero divergências
SELECT COUNT(*) AS divergencias
FROM nota_final_revista n
LEFT JOIN (
    SELECT id_revista, MAX(sjr) AS sjr FROM periodicos_detalhe
    WHERE year BETWEEN 2022 AND 2025 GROUP BY id_revista
) x USING (id_revista)
WHERE n.sjr_final IS NOT x.sjr OR (x.id_revista IS NOT NULL AND n.valido = 0);

-- @situacoes | Estado dos periódicos na base | contagens por estado
SELECT CASE WHEN tem_rank = 0 THEN 'sem Rank válido'
            WHEN valido = 0 THEN 'abaixo do corte'
            WHEN sjr_final IS NULL THEN 'elegível sem SJR'
            ELSE 'elegível com SJR' END AS situacao,
       COUNT(*) AS revistas
FROM nota_final_revista GROUP BY situacao;

-- @exemplo_dois_issns | Journal of Econometrics localizado por dois ISSNs | mesma revista e mesmo SJR
SELECT issn, id_revista, titulo, sjr_final, melhor_area, melhor_ano, nota_rank_origem
FROM nota_final_por_issn WHERE issn IN ('03044076', '18726895');

-- @titulos_ambiguos | Títulos normalizados que identificam revistas diferentes | existem candidatos que requerem escolha
SELECT title_norm, COUNT(*) AS revistas
FROM revista_titulos GROUP BY title_norm HAVING COUNT(*) > 1
ORDER BY revistas DESC, title_norm LIMIT 20;
