library(tidyverse)
library(rvest)
library(httr2)
library(dplyr)
library(stringr)
library(purrr)
library(tibble)


###URL search page###

search_url <- "https://www.zwangerschapspagina.nl/search/174107916/?q=centering&t=post&o=date"

page <- read_html(search_url)

###Finding/creating the links to the posts on the search page###
post_urls <- page |>
  html_elements("a[href*='posts/']") |>
  html_attr("href") |>
  unique()

post_urls
post_urls <- url_absolute(post_urls, search_url)

post_ids <- str_extract(post_urls, "(?<=/posts/)\\d+")
results <- tibble(
  post_id = post_ids,
  post_url = url_absolute(post_urls, search_url)
)

results

post_id <- "25220687"

post_url <- paste0(
  "https://www.zwangerschapspagina.nl/posts/",
  post_id,
  "/"
)

post_page <- read_html(post_url)
post <- post_page |>
  html_element(paste0("#post-", post_id))
post

###extract username, text and timestamp of post###
post |>
  html_elements("*") |>
  html_attr("class") |>
  unique()

###Create a function to extract username, text and timestamp of post###
scrape_post <- function(post_url) {
  
  # Extract post ID from URL
  post_id <- str_extract(
    post_url,
    "(?<=/posts/)\\d+"
  )
  
  # Download page
  page <- read_html(post_url)
  
  # Find the exact post
  post <- page |>
    html_element(paste0("#post-", post_id))
  
  # Check whether post was found
  if (is.na(post)) {
    warning("Post not found: ", post_id)
    
    return(tibble(
      post_id = post_id,
      username = NA_character_,
      timestamp = NA_character_,
      text = NA_character_,
      url = post_url
    ))
  }
  
  # Username
  username <- post |>
    html_element(".username") |>
    html_text2()
  
  # Timestamp
  timestamp <- post |>
    html_element(".DateTime") |>
    html_attr("title")
  
  # Text
  text <- post |>
    html_element(".messageText") |>
    html_text2()
  
  tibble(
    post_id = post_id,
    username = username,
    timestamp = timestamp,
    text = text,
    url = post_url
  )
}

###Extract the data from all posts on the first search results page###
get_search_results <- function(search_url) {
  
  page <- read_html(search_url)
  
  post_ids <- page |>
    html_elements("a[href*='posts/']") |>
    html_attr("href") |>
    str_extract("(?<=posts/)\\d+") |>
    unique() |>
    na.omit()
  
  tibble(
    post_id = post_ids,
    post_url = paste0(
      "https://www.zwangerschapspagina.nl/posts/",
      post_ids,
      "/"
    )
  )
}
results <- get_search_results(search_url)

posts <- map_dfr(
  results$post_url,
  scrape_post
)
posts

###Find all search pages###
get_all_search_pages <- function(search_url) {
  
  page <- read_html(
    search_url
  )
  
  if (is.null(page)) {
    return(search_url)
  }
  
  # Get all hrefs
  hrefs <- page |>
    html_elements("a[href]") |>
    html_attr("href") |>
    na.omit()
  
  # Extract all page numbers appearing in hrefs
  page_numbers <- hrefs |>
    str_extract("(?<=page=)\\d+") |>
    as.integer() |>
    na.omit()
  
  # Always include page 1
  max_page <- max(
    c(1, page_numbers)
  )
  
  message(
    "Detected search pages 1 through ",
    max_page
  )
  
  # Extract search ID
  search_id <- str_extract(
    search_url,
    "(?<=/search/)\\d+"
  )
  
  # Extract query string
  query <- str_extract(
    search_url,
    "(?<=\\?).*"
  )
  
  # Remove page parameter
  query <- str_replace(
    query,
    "page=\\d+&?",
    ""
  )
  
  query <- str_remove(
    query,
    "&$"
  )
  
  # Construct every page
  search_pages <- map_chr(
    seq_len(max_page),
    function(p) {
      
      if (p == 1) {
        
        paste0(
          "https://www.zwangerschapspagina.nl/search/",
          search_id,
          "/?",
          query
        )
        
      } else {
        
        paste0(
          "https://www.zwangerschapspagina.nl/search/",
          search_id,
          "/?page=",
          p,
          "&",
          query
        )
      }
    }
  )
  
  search_pages
}

search_pages <- get_all_search_pages(search_url)

search_pages

###Extract posts from all pages###
all_results <- map_dfr(
  search_pages,
  function(x) {
    
    message("")
    message("Extracting posts from: ", x)
    
    get_search_results(x)
  }
)


# Remove duplicate posts
all_results <- all_results |>
  distinct(post_id, .keep_all = TRUE)


message("")
message("Found ", nrow(all_results), " unique posts.")

###Scrape data of each post###
posts <- map_dfr(
  seq_len(nrow(all_results)),
  function(i) {
    
    message(
      "Scraping post ",
      i,
      " / ",
      nrow(all_results),
      ": ",
      all_results$post_id[i]
    )
    
    result <- scrape_post(
      all_results$post_url[i]
    )
    
    # Small delay between requests
    Sys.sleep(1)
    
    result
  }
)
print(posts)

write.csv(
  posts,
  "zwangerschapspagina_centering_posts.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

Zwangerschapspagina_data <- read_csv("zwangerschapspagina_centering_posts.csv")
View(Zwangerschapspagina_data)
