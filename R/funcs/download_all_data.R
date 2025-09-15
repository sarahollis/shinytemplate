download_all_data <- function(
    as_of = Sys.Date(), 
    start_date = as.Date("2022-01-01"), ### UPDATE, as needed
    agg = "DAY_AGG_VALIDATED",
    ll = "V_LINELIST",
    agg_date_var = date_reported, ### UPDATE, as needed
    ll_date_var = date_onset ### UPDATE, as needed
    ) {
  
  
  # auth details
  auth_pkg_outbreak <- list(
    "resource" = "b85362d6-c259-490b-bd51-c0a730011bef", # FOR UAT 
    #"resource" = "b85362d6-c259-490b-bd51-c0a730011bef", # corresponds to xMart app (PROD here, can use UAT)
    "tenant" = "f610c0b7-bd24-4b39-810b-3dc280afb590", # shared across systems - tenant ID under registered app 
    "app" = "5c650532-a9d2-4e95-bf2e-1c90f3b22d88", # Application ID under registered app 
    "password" = "zo98Q~_BTjjqhhi6RfVwz-sBXg4XcBcR5Aqudao9", # client secret under 
    "base_url" = "https://portal-uat.who.int/xmart-api/odata/"
    ) 
  
  
  # pull agg data 
  agg <- xmartpull::xpull(table = agg, use_ext = FALSE, auth = auth_pkg_outbreak, format = "csv", mart = "OUTBREAK") %>% 
    filter(between({{ agg_date_var }}, start_date, as_of))
  
  
  ## pull linelist data
  ll <- xmartpull::xpull(table = ll, use_ext = FALSE, auth = auth_pkg_outbreak, format = "csv", mart = "OUTBREAK") %>% 
    filter(between({{ ll_date_var }}, start_date, as_of))
  
  
  out <- list("agg" = agg, "ll" = ll)
  
  
  return(out)
  
}
