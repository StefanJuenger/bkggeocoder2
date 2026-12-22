ref_street AS (
    SELECT DISTINCT place_slug, street FROM addr WHERE street IS NOT NULL
),
place_n AS (
    SELECT place_slug, count(*) AS n, ln(count(*) + 1.0) + 1 AS wmax
    FROM ref_street GROUP BY place_slug
),
ref_tok AS (
    SELECT DISTINCT place_slug, street, tok
    FROM (SELECT place_slug, street, unnest(__tok__) AS tok FROM ref_street)
    WHERE tok <> ''
),
tok_idf AS (
    SELECT t.place_slug, t.tok, ln(p.n + 1.0) - ln(count(*) + 1.0) + 1 AS w
    FROM ref_tok t
    INNER JOIN place_n p ON p.place_slug = t.place_slug
    GROUP BY t.place_slug, t.tok, p.n
),
in_street AS (
    SELECT DISTINCT place_slug, street_cleaned AS street
    FROM input_norm WHERE street_cleaned IS NOT NULL
),
in_tok AS (
    SELECT DISTINCT place_slug, street, tok
    FROM (SELECT place_slug, street, unnest(__tok__) AS tok FROM in_street)
    WHERE tok <> ''
),
in_w AS (
    SELECT i.place_slug, i.street, i.tok,
        CASE
            WHEN length(i.tok) = 1 THEN __init_w__ * p.wmax
            ELSE COALESCE(d.w, __unseen__ * p.wmax)
        END AS w
    FROM in_tok i
    INNER JOIN place_n p ON p.place_slug = i.place_slug
    LEFT JOIN tok_idf d ON d.place_slug = i.place_slug AND d.tok = i.tok
),
tok_sim AS (
    SELECT * FROM (
        SELECT a.place_slug, a.tok AS in_tok, b.tok AS ref_tok,
            CASE
                WHEN length(a.tok) = 1 THEN
                    CASE WHEN starts_with(b.tok, a.tok) THEN 1.0 ELSE 0.0 END
                ELSE jaro_winkler_similarity(a.tok, b.tok)
            END AS s,
            EXISTS (
                SELECT 1 FROM tok_idf k
                WHERE k.place_slug = a.place_slug AND k.tok = a.tok
            ) AS known
        FROM (SELECT DISTINCT place_slug, tok FROM in_tok) a
        INNER JOIN tok_idf b ON b.place_slug = a.place_slug
    )
    WHERE s >= __tok_min__
        AND (length(in_tok) = 1 OR in_tok = ref_tok OR NOT known)
),
tok_pair AS (
    SELECT i.place_slug, i.street AS in_street, r.street AS ref_street,
        i.tok AS in_tok, r.tok AS ref_tok, i.w AS wi, d.w AS wr,
        length(i.tok) = 1 AS init,
        s.s AS s
    FROM in_w i
    INNER JOIN tok_sim s ON s.place_slug = i.place_slug AND s.in_tok = i.tok
    INNER JOIN ref_tok r ON r.place_slug = s.place_slug AND r.tok = s.ref_tok
    INNER JOIN tok_idf d ON d.place_slug = r.place_slug AND d.tok = r.tok
),
tok_in_side AS (
    SELECT place_slug, in_street, ref_street, sum(w * m) AS v FROM (
        SELECT place_slug, in_street, ref_street, in_tok,
            max(wi) AS w, max(s) AS m
        FROM tok_pair WHERE NOT init
        GROUP BY place_slug, in_street, ref_street, in_tok
    ) GROUP BY place_slug, in_street, ref_street
),
tok_in_neutral AS (
    SELECT place_slug, in_street, ref_street, sum(w) AS n FROM (
        SELECT place_slug, in_street, ref_street, in_tok, max(wi) AS w
        FROM tok_pair WHERE init
        GROUP BY place_slug, in_street, ref_street, in_tok
    ) GROUP BY place_slug, in_street, ref_street
),
tok_ref_side AS (
    SELECT place_slug, in_street, ref_street, sum(w * m) AS v FROM (
        SELECT place_slug, in_street, ref_street, ref_tok,
            max(wr) AS w, max(s) AS m
        FROM tok_pair WHERE NOT init
        GROUP BY place_slug, in_street, ref_street, ref_tok
    ) GROUP BY place_slug, in_street, ref_street
),
tok_ref_neutral AS (
    SELECT place_slug, in_street, ref_street, sum(w) AS n FROM (
        SELECT i.place_slug, i.in_street, i.ref_street, i.ref_tok,
            max(i.wr) AS w
        FROM tok_pair i
        WHERE i.init AND NOT EXISTS (
            SELECT 1 FROM tok_pair o
            WHERE NOT o.init
                AND o.place_slug = i.place_slug
                AND o.in_street = i.in_street
                AND o.ref_street = i.ref_street
                AND o.ref_tok = i.ref_tok
        )
        GROUP BY i.place_slug, i.in_street, i.ref_street, i.ref_tok
    ) GROUP BY place_slug, in_street, ref_street
),
tok_in_tot AS (
    SELECT place_slug, street, sum(w) AS w FROM in_w GROUP BY place_slug, street
),
tok_ref_tot AS (
    SELECT t.place_slug, t.street, sum(d.w) AS w
    FROM ref_tok t
    INNER JOIN tok_idf d ON d.place_slug = t.place_slug AND d.tok = t.tok
    GROUP BY t.place_slug, t.street
),
tok_score AS (
    SELECT k.place_slug, k.in_street, k.ref_street,
        (COALESCE(a.v, 0) + COALESCE(b.v, 0)) / NULLIF(
            (ti.w - COALESCE(an.n, 0)) + (tr.w - COALESCE(bn.n, 0)),
            0
        ) AS score
    FROM (
        SELECT DISTINCT place_slug, in_street, ref_street FROM tok_pair
    ) k
    LEFT JOIN tok_in_side a USING (place_slug, in_street, ref_street)
    LEFT JOIN tok_ref_side b USING (place_slug, in_street, ref_street)
    LEFT JOIN tok_in_neutral an USING (place_slug, in_street, ref_street)
    LEFT JOIN tok_ref_neutral bn USING (place_slug, in_street, ref_street)
    INNER JOIN tok_in_tot ti
        ON ti.place_slug = k.place_slug AND ti.street = k.in_street
    INNER JOIN tok_ref_tot tr
        ON tr.place_slug = k.place_slug AND tr.street = k.ref_street
),
