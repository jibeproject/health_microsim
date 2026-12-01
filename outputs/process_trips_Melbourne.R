library(DBI); library(duckdb); library(dplyr)

TRIPS_FILE <- "C:/Users/mbzd2/OneDrive - RMIT University/JIBE/JIBE-WP6/healthmicrosim/melbourne/scenOutput/base - 2026-08-10/trips.csv"
OUTDIR     <- "qa"
SUSPECT_ZONES <- c(2112615, 2143708, 2123516, 2143702, 2129014, 2113719, 2123711)

stopifnot(file.exists(TRIPS_FILE))
dir.create(OUTDIR, showWarnings = FALSE, recursive = TRUE)
con <- dbConnect(duckdb())
src <- sprintf("read_csv_auto('%s', SAMPLE_SIZE=1000000, nullstr='NA')", TRIPS_FILE)

trip_sql <- sprintf("
  SELECT \"p.ID\" AS person_id, \"t.id\" AS trip_id,
         originZone, destinationZone, departure_day, mode,
         CASE WHEN \"t.purpose\" IN ('HBW','HBE','HBA','HBS','HBR','HBO','RRT')
              THEN 2 ELSE 1 END AS t_factor,
         CASE mode WHEN 'autoDriver' THEN time_auto WHEN 'autoPassenger' THEN time_auto
                   WHEN 'pt' THEN time_pt WHEN 'walk' THEN time_walk
                   WHEN 'bicycle' THEN time_bike END AS trip_min,
         CASE mode WHEN 'walk' THEN \"t.distance_walk\"
                   WHEN 'bicycle' THEN \"t.distance_bike\"
                   ELSE \"t.distance_auto\" END AS trip_km
  FROM %s", src)

## ---- 1. trip duration and distance distributions by mode ------------------
cat("\n=== 1. trip-level quantiles by mode ===\n")
print(dbGetQuery(con, sprintf("
  SELECT mode, count(*) n,
         round(min(trip_min),2) min_t,
         round(quantile_cont(trip_min,0.5),2)  p50_t,
         round(quantile_cont(trip_min,0.99),2) p99_t,
         round(max(trip_min),1) max_t,
         round(quantile_cont(trip_km,0.5),2)   p50_km,
         round(max(trip_km),1) max_km
  FROM (%s) GROUP BY 1 ORDER BY 2 DESC", trip_sql)))

## ---- 2. impossible single trips -------------------------------------------
cat("\n=== 2. implausible single trips ===\n")
print(dbGetQuery(con, sprintf("
  SELECT mode,
         count(*) FILTER (WHERE trip_min > 180)  AS gt_3h,
         count(*) FILTER (WHERE trip_min > 300)  AS gt_5h,
         count(*) FILTER (WHERE trip_min > 1440) AS gt_24h,
         count(*) FILTER (WHERE trip_min <= 0)   AS le_zero,
         count(*) FILTER (WHERE trip_km  <= 0)   AS zero_km,
         count(*) FILTER (WHERE trip_min IS NULL) AS null_time
  FROM (%s) GROUP BY 1 ORDER BY 2 DESC", trip_sql)))

## ---- 3. impossible speeds --------------------------------------------------
cat("\n=== 3. speed outliers (km/h) ===\n")
print(dbGetQuery(con, sprintf("
  SELECT mode, count(*) n,
         round(quantile_cont(trip_km/NULLIF(trip_min,0)*60, 0.5), 2)  p50,
         round(quantile_cont(trip_km/NULLIF(trip_min,0)*60, 0.99), 2) p99,
         round(max(trip_km/NULLIF(trip_min,0)*60), 1) max_kmh,
         count(*) FILTER (WHERE trip_km/NULLIF(trip_min,0)*60 > 200) AS gt200kmh
  FROM (%s) WHERE trip_min > 0 GROUP BY 1 ORDER BY 2 DESC", trip_sql)))

## ---- 4. person weekly totals from trips -----------------------------------
cat("\n=== 4. people whose trips exceed a 168 h week ===\n")
person <- dbGetQuery(con, sprintf("
  SELECT person_id, sum(trip_min*t_factor)/60 AS travel_h,
         sum(t_factor) AS legs, count(*) AS rows_,
         sum(CASE WHEN mode='walk'    THEN trip_min*t_factor ELSE 0 END)/60 AS walk_h,
         sum(CASE WHEN mode='bicycle' THEN trip_min*t_factor ELSE 0 END)/60 AS bike_h,
         any_value(originZone) AS a_zone
  FROM (%s) GROUP BY 1 HAVING sum(trip_min*t_factor)/60 > 24
  ORDER BY 2 DESC", trip_sql))
cat("people with >24 h/week from trips:", nrow(person), "\n")
cat("of those, >168 h/week:", sum(person$travel_h > 168), "\n\n")
print(head(person, 15))
write.csv(person, file.path(OUTDIR, "base_trips_long_travellers.csv"), row.names = FALSE)

## ---- 5. the suspect zones --------------------------------------------------
cat("\n=== 5. suspect zones vs the rest ===\n")
print(dbGetQuery(con, sprintf("
  WITH t AS (%s)
  SELECT CASE WHEN originZone IN (%s) THEN 'suspect' ELSE 'other' END AS grp,
         mode, count(*) n,
         round(avg(trip_min),2) avg_min, round(max(trip_min),1) max_min,
         round(avg(trip_km),2)  avg_km,  round(max(trip_km),1)  max_km
  FROM t GROUP BY 1,2 ORDER BY 2,1", trip_sql,
                              paste(SUSPECT_ZONES, collapse = ","))))

cat("\n--- per-zone summary for the suspect list ---\n")
print(dbGetQuery(con, sprintf("
  WITH t AS (%s)
  SELECT originZone, count(*) n_trips, count(DISTINCT person_id) n_people,
         round(avg(trip_min),2) avg_min, round(max(trip_min),1) max_min,
         round(avg(trip_km),2) avg_km, round(max(trip_km),1) max_km
  FROM t WHERE originZone IN (%s) GROUP BY 1 ORDER BY 4 DESC", trip_sql,
                              paste(SUSPECT_ZONES, collapse = ","))))

## ---- 6. trips of the worst individuals ------------------------------------
WORST <- c(3459990, 3472980, 3482342, 3470625, 3480774, 3475407, 3478824, 3478818)
cat("\n=== 6. trips belonging to the most extreme people ===\n")
print(dbGetQuery(con, sprintf("
  SELECT person_id, mode, count(*) n_rows, sum(t_factor) legs,
         round(sum(trip_min*t_factor)/60,1) hours,
         round(avg(trip_min),1) avg_min, round(max(trip_min),1) max_min,
         round(avg(trip_km),2) avg_km, round(max(trip_km),1) max_km
  FROM (%s) WHERE person_id IN (%s)
  GROUP BY 1,2 ORDER BY 1, 5 DESC", trip_sql, paste(WORST, collapse = ","))))

cat("\n--- all trips of the single worst record (id 3459990) ---\n")
print(dbGetQuery(con, sprintf("
  SELECT trip_id, departure_day, mode, originZone, destinationZone,
         round(trip_min,2) trip_min, round(trip_km,3) trip_km, t_factor
  FROM (%s) WHERE person_id = 3459990 ORDER BY trip_min DESC LIMIT 20", trip_sql)))

## ---- 7. trips per person, for the noise join ------------------------------
cat("\n=== 7. trips per person ===\n")
print(dbGetQuery(con, sprintf("
  WITH p AS (SELECT person_id, sum(t_factor) legs FROM (%s) GROUP BY 1)
  SELECT round(quantile_cont(legs,0.5),1) p50, round(quantile_cont(legs,0.9),1) p90,
         round(quantile_cont(legs,0.99),1) p99, max(legs) max_legs,
         count(*) FILTER (WHERE legs > 100) AS gt100_legs
  FROM p", trip_sql)))

dbExecute(con, sprintf("
  COPY (SELECT person_id, sum(t_factor) legs, sum(trip_min*t_factor)/60 travel_h
        FROM (%s) GROUP BY 1)
  TO '%s' (FORMAT parquet)", trip_sql, file.path(OUTDIR, "base_person_trip_totals.parquet")))
cat("\nwrote qa/base_person_trip_totals.parquet\n")

dbDisconnect(con, shutdown = TRUE)