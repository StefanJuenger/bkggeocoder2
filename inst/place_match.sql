WITH ref_norm AS (
    SELECT
        place,
        place_add,
        zip_code,
        place_slug,
        trim(concat(place, ' ', COALESCE(place_add, ''))) AS place_full,
        __place_simple__ AS place_simple,
        __place_bare__ AS place_bare,
        zip_code AS zip_code
    FROM read_parquet(__places_path__)
),
ref AS (
    SELECT
        *,
        __place_block__ AS place_block,
        __zip_block__ AS zip_block
    FROM ref_norm
),
input_norm AS (
    SELECT
        *,
        __place_match_key__ AS place_simple,
        zip_match_key AS zip_code
    FROM __input_tbl__
),
input AS (
    SELECT
        *,
        __place_block__ AS place_block,
        __zip_block__ AS zip_block
    FROM input_norm
),
scored AS (
    SELECT
        input.*,
        ref.place_full AS place_matched,
        ref.zip_code AS zip_code_matched,
        ref.place_slug,
        -- Ort similarity: both sides normalized identically via nk_plain().
        -- A missing input value is neutral (1.0) so that the other
        -- component decides; rows without any candidate stay NULL.
        CASE
            WHEN ref.place_slug IS NULL THEN NULL
            WHEN input.place_simple IS NULL OR input.place_simple = '' THEN 1.0
            ELSE GREATEST(
                jaro_winkler_similarity(input.place_simple, ref.place_simple),
                jaro_winkler_similarity(input.place_simple, ref.place_bare)
            )
        END AS place_score,
        -- PLZ similarity: fuzzy, not exact, so a single-digit typo is
        -- penalized rather than filtered out. Uses zip_match_key (post
        -- input fixes), not the raw column.
        CASE
            WHEN ref.place_slug IS NULL THEN NULL
            WHEN __ignore_zip__ THEN 1.0
            WHEN input.zip_match_key IS NULL OR input.zip_match_key = '' THEN 1.0
            ELSE jaro_winkler_similarity(input.zip_match_key, ref.zip_code)
        END AS zip_score,
        -- kombinierter Score (multiplikativ stabiler)
        (place_score * zip_score) AS total_score
    FROM input
    LEFT JOIN ref
    __join_spec__
)
SELECT *
FROM scored
    QUALIFY ROW_NUMBER() OVER (
    PARTITION BY __part_by__
    ORDER BY
        -- An exact zip match (zip_score = 1.0) with a plausible place
        -- score (>= 0.6) always wins over a fuzzy-zip candidate,
        -- regardless of total_score: same-block zip codes alone already
        -- score ~0.8-0.92 via jaro_winkler, too close to 1.0 to reliably
        -- protect a correct-but-imperfect place match otherwise. Fuzzy
        -- candidates only compete when no exact-zip candidate clears
        -- this bar (i.e. an actual zip-code typo).
        (zip_score >= 0.999 AND place_score >= 0.6) DESC,
        total_score DESC,
        place_matched
    ) = 1