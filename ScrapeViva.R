library(tidyverse)
library(rvest)
library(httr2)
library(dplyr)
library(stringr)
library(purrr)
library(tibble)


###URL search first page###

search_url <- "https://forum.viva.nl/search.php?st=0&sk=t&sd=d&sr=posts&keywords=centering"
page <- read_html(search_url)

### Find the links for the urls to the right post topics on the first page
post_urls <- page |>
  html_elements("a[href*='hilit=centering']") |>
  html_attr("href") |>
  unique()
post_urls <- str_remove(post_urls, "\\?.*$")
post_urls <- url_absolute(post_urls, search_url)
post_urls


### get all pages of all search results to check

count_pages <- function(base_url,
                        page_selector = ".post__body",
                        max_pages = 100) {
  previous_signature <- NULL
  last_page <- 1
  
  for (page_number in 2:max_pages) {
    page_url <- paste0(base_url, "/", page_number)
    
    page <- tryCatch(
      read_html(page_url),
      error = function(e) NULL
    )
    
    if (is.null(page)) {
      break
    }
    
    posts <- html_elements(page, page_selector)
    
    if (length(posts) == 0) {
      break
    }
    # Create a simple signature from the page's post text
    current_signature <- paste(
      html_text2(posts),
      collapse = "\n"
    )
    
    # Stop if this page repeats the previous page
    if (identical(current_signature, previous_signature)) {
      break
    }
    
    previous_signature <- current_signature
    last_page <- page_number
  }
  
  tibble(
    url = base_url,
    number_of_pages = last_page
  )
}

page_counts <- map_dfr(post_urls, count_pages)
page_counts

###Find the topics of all search pages### 
get_topic_urls <- function(search_url,
                           topic_selector,
                           step = 25,
                           max_pages = 17) {
  
  all_topic_urls <- character()
  previous_topic_urls <- character()
  
  for (page_number in seq_len(max_pages)) {
    
    start <- (page_number - 1) * step
    
    page_url <- if (start == 0) {
      search_url
    } else {
      paste0(search_url, "&start=", start)
    }
    
    message("Reading: ", page_url)
    
    html <- tryCatch(
      read_html(page_url),
      error = function(e) NULL
    )
    
    if (is.null(html)) {
      break
    }
    
    topic_urls <- html |>
      html_elements("a[href*='hilit=centering']") |>
      html_attr("href") |>
      na.omit() |>
      url_absolute(page_url) |>
      unique()
    
    # Stop if no topic links are found
    if (length(topic_urls) == 0) {
      break
    }
    
    # Stop if the same results appear twice
    if (identical(topic_urls, previous_topic_urls)) {
      break
    }
    
    all_topic_urls <- c(all_topic_urls, topic_urls)
    previous_topic_urls <- topic_urls
  }
  
  unique(all_topic_urls)
}

All_topics <-get_topic_urls(search_url)
All_topics <- str_remove(All_topics, "\\?.*$")

### Scraper to get the username, timestamp and text of each post
scrape_posts <- function(post_url, max_pages = 100) {
  
  # Find how many pages this post/thread has
  page_info <- count_pages(
    base_url = post_url,
    page_selector = ".post__body",
    max_pages = max_pages
  )
  
  number_of_pages <- page_info$number_of_pages
  
  # Build the URLs for all pages
  page_urls <- if (number_of_pages == 1) {
    post_url
  } else {
    c(
      post_url,
      paste0(post_url, "/", 2:number_of_pages)
    )
  }
  
  # Read and scrape each page
  map_dfr(page_urls, \(page_url) {
    
    html <- read_html(page_url)
    
    username <- html |>
      html_elements(".post__info--author") |>
      html_text2()
    
    timestamp <- html |>
      html_elements(".post__info--date") |>
      html_text2()
    
    text <- html |>
      html_elements(".post__body") |>
      html_text2()
    
    tibble(
      username = username,
      timestamp = timestamp,
      text = text,
      url = page_url
    )
  }) |>
    filter(
      str_detect(
        text,
        regex("\\bcentering\\b", ignore_case = TRUE)
      )|
        str_detect(
          url,
          regex("\\bcentering\\b", ignore_case = TRUE)
        )  
    )
  # Small delay between requests
  Sys.sleep(1)
}
posts_1 <- map_dfr(post_urls, scrape_posts)
Posts_all <- map_dfr(All_topics, scrape_posts)
Posts_all <- distinct(Posts_all)
View(Posts_all)
write.csv(
  Posts_all,
  "viva_centering_posts.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
