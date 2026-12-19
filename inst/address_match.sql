WITH addr AS (
    SELECT
        *,
        __street__ AS street_norm,
        __hn__ AS hn_norm
    FROM read_parquet([__pq_path__])
),
input_norm AS (
    SELECT
        *,
        __street_clean__ AS street_norm,
        __hn_clean__ AS hn_norm
    FROM __input_tbl__
),
street_match AS (
    SELECT
        input.".iid",
        input.street_input,
        input.street_cleaned,
        input.hn_norm AS input_hn_norm,
        input.house_number_input,
        input.house_number_cleaned,
        input.whole_address_input,
        input.zip_code_input,
        input.place_input,
        addr.street AS street_output,
        addr.zip_code AS zip_code_output,
        addr.place AS place_output,
        addr.place_slug,
        jaro_winkler_similarity(input.street_norm, addr.street_norm) AS street_score
    FROM input_norm input
    INNER JOIN addr
        ON input.place_slug = addr.place_slug
        AND (__full_places__ OR input.zip_code_matched = addr.zip_code)
    QUALIFY ROW_NUMBER() OVER (
        PARTITION BY input.".iid"
        ORDER BY street_score DESC
    ) = 1
),
hn_match AS (
    SELECT
        sm.".iid",
        sm.street_input,
        sm.street_cleaned,
        sm.house_number_input,
        sm.house_number_cleaned,
        sm.whole_address_input,
        sm.zip_code_input,
        sm.place_input,
        sm.street_score,
        addr2.street AS street_output,
        addr2.house_number_full AS house_number_output,
        addr2.zip_code AS zip_code_output,
        addr2.place AS place_output,
        addr2.whole_address AS whole_address_output,
        addr2.whole_address_add,
        addr2.RS,
        addr2.x,
        addr2.y,

        -- Compute numeric house number distance by extracting numeric characters
        abs(
            TRY_CAST(regexp_extract(sm.input_hn_norm, '[0-9]+', 0) AS INT) -
            TRY_CAST(regexp_extract(addr2.hn_norm, '[0-9]+', 0) AS INT)
        ) AS hn_diff,

        -- Compute house number score as the highest score between string distance
        -- and penalized numeric distance. This uses the house number decay, which
        -- can be provided by the user
        GREATEST(
            jaro_winkler_similarity(sm.input_hn_norm, addr2.hn_norm),
            CASE WHEN hn_diff > 0 THEN GREATEST(0, 1 - __hn_num_decay__ * hn_diff) ELSE 0 END
        ) AS house_number_score
    FROM street_match sm
    INNER JOIN addr addr2
    ON sm.place_slug = addr2.place_slug
        AND (__full_places__ OR sm.zip_code_output = addr2.zip_code)
    AND sm.street_output = addr2.street
        QUALIFY ROW_NUMBER() OVER (
    PARTITION BY sm.".iid"
    
    ORDER BY
        -- 1. match by direct match
        (sm.input_hn_norm = addr2.hn_norm) DESC,

        -- 2. match by numeric distance
        hn_diff ASC NULLS LAST,

        -- 3. match by string distance
        house_number_score DESC,

        -- 4. tie breaker: lower house number first
        TRY_CAST(regexp_extract(addr2.hn_norm, '[0-9]+', 0) AS INT) ASC NULLS LAST,
        (addr2.hn_norm = regexp_extract(addr2.hn_norm, '[0-9]+', 0)) DESC,

        -- 5. tie breaker: sort by whole string
        addr2.hn_norm ASC,
        addr2.whole_address ASC
    ) = 1
)
SELECT * FROM hn_match