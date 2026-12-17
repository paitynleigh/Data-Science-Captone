# get_city_photos.R
# Run ONCE. It looks up a reusable photo for each city on
# Wikimedia Commons and saves the photo link, photographer, and license to
# city_photos.csv, which app.R reads. 

library(httr2)
library(readr)
library(dplyr)
library(stringr)
library(purrr)
library(tibble)


ua <- "RentalAccessDashboard/1.0 (student project; richardsonpai2338@gmail.com)"

cities <- read_csv("city_rental_registry_access_v4.csv", show_col_types = FALSE) |>
  select(city, state)

# Wikipedia article title for each city (its lead image is used as the photo)
wiki_titles <- c(
  "New York" = "New_York_City", "Los Angeles" = "Los_Angeles",
  "Chicago" = "Chicago", "Houston" = "Houston",
  "Phoenix" = "Phoenix,_Arizona", "Philadelphia" = "Philadelphia",
  "San Antonio" = "San_Antonio", "San Diego" = "San_Diego",
  "Dallas" = "Dallas", "Jacksonville" = "Jacksonville,_Florida",
  "Fort Worth" = "Fort_Worth,_Texas", "San Jose" = "San_Jose,_California",
  "Austin" = "Austin,_Texas", "Charlotte" = "Charlotte,_North_Carolina",
  "Columbus" = "Columbus,_Ohio", "Indianapolis" = "Indianapolis",
  "San Francisco" = "San_Francisco", "Seattle" = "Seattle",
  "Denver" = "Denver", "Oklahoma City" = "Oklahoma_City",
  "Nashville" = "Nashville,_Tennessee", "Washington" = "Washington,_D.C.",
  "El Paso" = "El_Paso,_Texas", "Las Vegas" = "Las_Vegas",
  "Boston" = "Boston", "Memphis" = "Memphis,_Tennessee"
)

# To swap in a different photo, find it on commons.wikimedia.org and add its
# exact file name here, for example:
# overrides <- c("Seattle" = "Seattle Skyline.jpg")
overrides <- c()

wm_get <- function(url, query = list()) {
  request(url) |>
    req_user_agent(ua) |>
    req_url_query(!!!query) |>
    req_retry(max_tries = 3) |>
    req_perform() |>
    resp_body_json()
}


or_na <- function(x) if (is.null(x) || length(x) == 0) NA_character_ else as.character(x)

clean_html <- function(x) {
  x <- or_na(x)
  x <- str_replace_all(x, "<[^>]+>", "")
  x <- str_replace_all(x, c("&amp;" = "&", "&quot;" = "\"", "&#39;" = "'", "&lt;" = "<", "&gt;" = ">"))
  str_squish(x)
}

lookup_city <- function(city) {
  if (city %in% names(overrides)) {
    fname <- overrides[[city]]
  } else {
    s <- wm_get(paste0("https://en.wikipedia.org/api/rest_v1/page/summary/",
                       URLencode(wiki_titles[[city]])))
    orig <- s$originalimage$source
    # keep only files hosted on Wikimedia Commons (they carry open licenses)
    if (is.null(orig) || !str_detect(orig, "/wikipedia/commons/")) {
      message(city, ": lead image is not on Commons, skipped")
      return(NULL)
    }
    clean <- sub("\\?.*$", "", orig)
    fname <- if (str_detect(clean, "/thumb/")) basename(dirname(clean)) else basename(clean)
    fname <- URLdecode(fname)
  }
  
  j <- wm_get("https://commons.wikimedia.org/w/api.php",
              list(action = "query", titles = paste0("File:", fname),
                   prop = "imageinfo", iiprop = "extmetadata|url",
                   iiurlwidth = 960, format = "json"))
  info <- j$query$pages[[1]]$imageinfo[[1]]
  if (is.null(info)) {
    message(city, ": file not found on Commons: ", fname)
    return(NULL)
  }
  em   <- info$extmetadata
  
  lic <- or_na(em$LicenseShortName$value)
  ok  <- !is.na(lic) && str_detect(
    lic, regex("^(CC BY(-SA)? [0-9.]+|CC0|Public domain|PD)", ignore_case = TRUE))
  if (!ok) {
    message(city, ": license '", lic, "' is not on the allowed list, skipped")
    return(NULL)
  }
  
  tibble(
    city        = city,
    image_url   = or_na(if (!is.null(info$thumburl)) info$thumburl else info$url),
    credit      = clean_html(em$Artist$value),
    license     = lic,
    license_url = or_na(em$LicenseUrl$value),
    source_page = or_na(info$descriptionurl)
  )
}

photos <- map(cities$city, \(cty) {
  Sys.sleep(0.4)
  tryCatch(lookup_city(cty),
           error = function(e) { message(cty, ": ", conditionMessage(e)); NULL })
}) |>
  compact() |>
  bind_rows()

missing <- setdiff(cities$city, photos$city)
if (length(missing)) message("No usable photo for: ", paste(missing, collapse = ", "))

write_csv(photos, "city_photos.csv")
print(photos |> select(city, license, credit), n = Inf)

