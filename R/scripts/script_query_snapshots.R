  require(DBI)
  require(odbc)
  require(tidyverse)
  require(lubridate)
  
  ## NOTE - you need server access to XMART for this (most people do not)
  
  db_x <- dbConnect(odbc(), Driver = "SQL Server", Server = "ssdb234", 
                    Database = "XMART_4", Trusted_Connection = "True")
  
  
  
  date <- floor_date(Sys.Date(), "week", week_start = 6)
  
  # last 8 weeks
  dates <- date - seq(0, 7*8, by = 7)
  
  query <-glue::glue(
    "DECLARE @RequestDate AS date = '{dates}'
  SELECT
  s.*,
  s.Sys_CommitDateUtc,
  a.Sys_CommitDateUtc AS ArchiveDate
  FROM mpx.zar_LINELIST_EURO_TOHQ s WITH (NOLOCK)
  LEFT JOIN
  (
    SELECT DISTINCT Sys_BatchID, Sys_CommitDateUTC
    FROM mpx.zar_LINELIST_EURO_TOHQ WITH (NOLOCK)
  ) a
  ON
  a.Sys_BatchID = s.Sys_ArchivedByBatchID
  WHERE
  CONVERT(date, s.Sys_CommitDateUtc) <= @RequestDate
  AND
  CONVERT(date, ISNULL(a.Sys_CommitDateUtc, getutcdate())) >= @RequestDate
  AND
  s.Sys_IsDeleted = 0
  "
  )
  
  
  
  out_db <- 
    map(
      query,
      ~dbGetQuery(db_x, 
                  .x,
                  stringsAsFactors=FALSE)
    ) %>% 
    map(
      ~.x[, -103] %>% 
        as.tibble()
    )
  
  names(out_db) <- dates
  
  if (!dir.exists("data/snapshots")) {
    dir.create("data/snapshots")
  }
  
  write_rds(out_db, here::here("data/snapshots", paste0("snapshot_euro_", Sys.Date(), ".rds")))
  
  
  query_paho <-glue::glue(
    "DECLARE @RequestDate AS date = '{dates}'
  SELECT
  s.*,
  s.Sys_CommitDateUtc,
  a.Sys_CommitDateUtc AS ArchiveDate
  FROM mpx.zar_LINELIST_PAHO_TOHQ s WITH (NOLOCK)
  LEFT JOIN
  (
    SELECT DISTINCT Sys_BatchID, Sys_CommitDateUTC
    FROM mpx.zar_LINELIST_PAHO_TOHQ WITH (NOLOCK)
  ) a
  ON
  a.Sys_BatchID = s.Sys_ArchivedByBatchID
  WHERE
  CONVERT(date, s.Sys_CommitDateUtc) <= @RequestDate
  AND
  CONVERT(date, ISNULL(a.Sys_CommitDateUtc, getutcdate())) >= @RequestDate
  AND
  s.Sys_IsDeleted = 0
  "
  )
  
  out_db_paho <- 
    map(
      query_paho,
      ~dbGetQuery(db_x, 
                  .x,
                  stringsAsFactors=FALSE)
    ) %>% 
    map(
      ~.x[, -103] %>% 
        as.tibble()
    )
  
  names(out_db_paho) <- dates
  
  if (!dir.exists("data/snapshots")) {
    dir.create("data/snapshots")
  }
  
  write_rds(out_db_paho, here::here("data/snapshots", paste0("snapshot_paho_", Sys.Date(), ".rds")))
  
  
  
  query_rest <-glue::glue(
    "DECLARE @RequestDate AS date = '{dates}'
  SELECT
  s.*,
  s.Sys_CommitDateUtc,
  a.Sys_CommitDateUtc AS ArchiveDate
  FROM mpx.zar_LINELIST_CORE s WITH (NOLOCK)
  LEFT JOIN
  (
    SELECT DISTINCT Sys_BatchID, Sys_CommitDateUTC
    FROM mpx.zar_LINELIST_CORE WITH (NOLOCK)
  ) a
  ON
  a.Sys_BatchID = s.Sys_ArchivedByBatchID
  WHERE
  CONVERT(date, s.Sys_CommitDateUtc) <= @RequestDate
  AND
  CONVERT(date, ISNULL(a.Sys_CommitDateUtc, getutcdate())) >= @RequestDate
  AND
  s.Sys_IsDeleted = 0
  "
  )
  
  out_db_rest <- 
    map(
      query_rest,
      ~dbGetQuery(db_x, 
                  .x,
                  stringsAsFactors=FALSE)
    ) %>% 
    map(
      ~.x[, -81] %>% 
        as.tibble()
    )
  
  names(query_rest) <- dates
  
  if (!dir.exists("data/snapshots")) {
    dir.create("data/snapshots")
  }
  
  write_rds(out_db_rest, here::here("data/snapshots", paste0("snapshot_rest_", Sys.Date(), ".rds")))
  
