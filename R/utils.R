`%c%` <- function(x,y){
  ifelse(!is.na(x),x,y)
}

# Read a PFR page through the ScrapeOps proxy. PFR blocks direct requests from
# GitHub runners ("cannot open the connection" since ~2026-10-01).
.pfr_read_html <- function(url) {
  response <- url |>
    undercover::scrapeops_request(
      scrapeops_options = list(optimize_request = "TRUE"),
      retry_delay = 5L,
      retry_times = 5L
    )
  attr(response, "response") |>
    httr::content(as = "text", encoding = "UTF-8") |>
    xml2::read_html()
}
