library(tidyverse)
library(rvest)
library(httr2)
library(dplyr)
library(stringr)
library(purrr)
library(tibble)

###URL search page###

search_url <- "https://community.24baby.nl/forum?page=1&search=centering"
search_url2 <- "https://community.24baby.nl/forum?page=2&search=centering"

page <- read_html(search_url)
page2 <- read_html(search_url2)

links <- page |>
  html_elements("a") |>
  html_attr("href") |>
  na.omit() |>
  unique()
links2 <- page2 |>
  html_elements("a") |>
  html_attr("href") |>
  na.omit() |>
  unique()
# Keep only 24baby community post URLs

post_urls <- url_absolute(
  links,
  "https://community.24baby.nl/"
)
post_urls2 <- url_absolute(
  links2,
  "https://community.24baby.nl/"
)

post_urls <- post_urls[
  str_detect(post_urls, "/forum/") &
    !str_detect(post_urls, "/tag/|/nieuw")
]
post_urls2 <- post_urls2[
  str_detect(post_urls2, "/forum/") &
    !str_detect(post_urls2, "/tag/|/nieuw")
]

###Find the elements that contain the username, timestamp and post text
page <- read_html(post_urls[1])
page |>
  html_elements("body") |>
  html_text2()

page |>
  html_elements("[class]") |>
  html_attr("class") |>
  unique()

page |>
  html_element(".username-date") |>
  html_text2()
page |>
  html_element(".username-date") |>
  html_elements("*") |>
  html_text2()
page |>
  html_elements(".username-date") |>
  html_text2()
page |>
  html_elements(".html-content.style-paragraph") |>
  html_text2()
page |>
  html_element(".username-date") |>
  html_structure()

page |> html_elements(".username-date") |> length()

page |> html_elements(".html-content") |> length()

page |> html_elements(".username-date") |> .[[2]] |> xml_parent() |> html_structure()
html <- as.character(page)

str_detect(html, fixed("Er is niet zoiets als doorbetaald worden"))

page |>
  html_elements(xpath = "//*[contains(text(), 'Er is niet zoiets als doorbetaald')]") |>
  html_structure()
page |>
  html_elements(xpath = "//*[contains(text(), 'Er is niet zoiets als doorbetaald')]") |>
  html_structure()


page |>
  html_elements("script") |>
  html_text2() |>
  str_subset(regex("comment|message|reply|topic", ignore_case = TRUE))




###Scrape function for the main post: text, username and timestamp
get_post <- function(url) {
  
  page <- read_html(url)
  
  metadata <- page |>
    html_element(".username-date") |>
    html_text2() |>
    str_extract_all("\\[[^]]+\\]") |>
    unlist()
  
  username <- if (length(metadata) >= 1) {
    str_remove_all(metadata[1], "\\[|\\]")
  } else {
    NA_character_
  }
  
  timestamp <- if (length(metadata) >= 2) {
    str_remove_all(metadata[2], "\\[|\\]")
  } else {
    NA_character_
  }
  
  post_text <- page |>
    html_element(".html-content.style-paragraph") |>
    html_text2()
  
  tibble(
    url = url,
    username = username,
    timestamp = timestamp,
    post_text = post_text
  )
}
get_post(post_urls[1])

### Scrape function for the main post and comments to the post 

library(rvest)
library(stringr)
library(dplyr)
library(purrr)
library(tibble)

scrape_24baby_b <- function(url) {
  
  message("Scraping: ", url)
  
  page <- read_html(url)
  
  # ------------------------------------------------------------
  # 1. Get the Nuxt data
  # ------------------------------------------------------------
  
  nuxt_script <- page |>
    html_element("#__NUXT_DATA__") |>
    html_text2()
  
  if (is.na(nuxt_script) || length(nuxt_script) == 0) {
    stop("Could not find __NUXT_DATA__")
  }
  
  # Parse the Nuxt/devalue data
  data <- jsonlite::fromJSON(
    nuxt_script,
    simplifyVector = FALSE
  )
  
  # ------------------------------------------------------------
  # 2. Helper: Nuxt uses zero-based references
  # ------------------------------------------------------------
  
  resolve <- function(index) {
    if (is.null(index) || length(index) == 0) {
      return(NULL)
    }
    
    if (!is.numeric(index)) {
      return(NULL)
    }
    
    index <- as.integer(index)
    
    if (index < 0 || index >= length(data)) {
      return(NULL)
    }
    
    data[[index + 1]]
  }
  
  # ------------------------------------------------------------
  # 3. Get a field index from a Nuxt object
  # ------------------------------------------------------------
  
  get_field <- function(object, field) {
    
    if (!is.list(object)) {
      return(NULL)
    }
    
    # Convert values to character where possible
    values <- map_chr(
      object,
      ~ if (length(.x) == 1 && is.character(.x))
        .x
      else
        NA_character_
    )
    
    pos <- which(values == field)
    
    if (length(pos) == 0) {
      return(NULL)
    }
    
    object[[pos[1] + 1]]
  }
  
  # ------------------------------------------------------------
  # 4. Resolve a PublicUser and get username
  # ------------------------------------------------------------
  
  get_username <- function(user_ref) {
    
    if (is.null(user_ref) ||
        !is.list(user_ref) ||
        is.null(user_ref$`__ref`)) {
      return(NA_character_)
    }
    
    user_object <- resolve(user_ref$`__ref`)
    
    if (is.null(user_object)) {
      return(NA_character_)
    }
    
    username_index <- get_field(
      user_object,
      "username"
    )
    
    if (is.null(username_index)) {
      return(NA_character_)
    }
    
    username <- resolve(username_index)
    
    if (is.null(username)) {
      return(NA_character_)
    }
    
    as.character(username)
  }
  
  # ------------------------------------------------------------
  # 5. Find all Message objects
  # ------------------------------------------------------------
  
  # The Apollo cache is normally the 5th element
  cache <- data[[5]]
  
  cache_names <- names(cache)
  
  message_names <- cache_names[
    str_detect(cache_names, "^Message:")
  ]
  
  if (length(message_names) == 0) {
    warning("No Message objects found")
    return(tibble())
  }
  
  # Nuxt indexes of the Message objects
  message_indexes <- map_int(
    message_names,
    ~ as.integer(cache[[.x]])
  )
  
  # ------------------------------------------------------------
  # 6. Extract each Message
  # ------------------------------------------------------------
  
  messages <- map_dfr(
    message_indexes,
    function(message_index) {
      
      message_object <- resolve(message_index)
      
      if (is.null(message_object)) {
        return(tibble())
      }
      
      # Field indexes
      id_index <- get_field(
        message_object,
        "id"
      )
      
      content_index <- get_field(
        message_object,
        "content"
      )
      
      timestamp_index <- get_field(
        message_object,
        "insertedAt"
      )
      
      user_index <- get_field(
        message_object,
        "user"
      )
      
      topic_index <- get_field(
        message_object,
        "topic"
      )
      
      reply_index <- get_field(
        message_object,
        "replyTo"
      )
      
      # Values
      message_id <- resolve(id_index)
      
      content <- resolve(content_index)
      
      timestamp <- resolve(timestamp_index)
      
      user_ref <- resolve(user_index)
      
      username <- get_username(user_ref)
      
      # Topic
      topic_id <- NA_character_
      
      if (!is.null(topic_index)) {
        
        topic_ref <- resolve(topic_index)
        
        if (is.list(topic_ref) &&
            !is.null(topic_ref$`__ref`)) {
          
          topic_object <- resolve(
            topic_ref$`__ref`
          )
          
          topic_id_index <- get_field(
            topic_object,
            "id"
          )
          
          if (!is.null(topic_id_index)) {
            topic_id <- as.character(
              resolve(topic_id_index)
            )
          }
        }
      }
      
      # Reply-to
      reply_to <- NA_character_
      
      if (!is.null(reply_index)) {
        
        reply_ref <- resolve(reply_index)
        
        if (is.list(reply_ref) &&
            !is.null(reply_ref$`__ref`)) {
          
          reply_object <- resolve(
            reply_ref$`__ref`
          )
          
          reply_id_index <- get_field(
            reply_object,
            "id"
          )
          
          if (!is.null(reply_id_index)) {
            reply_to <- as.character(
              resolve(reply_id_index)
            )
          }
        }
      }
      
      tibble(
        url = url,
        message_id = as.character(message_id),
        username = username,
        timestamp = as.character(timestamp),
        text = as.character(content),
        topic_id = topic_id,
        reply_to = reply_to
      )
    }
  )
  
  # ------------------------------------------------------------
  # 7. Return messages in their original order
  # ------------------------------------------------------------
  
  messages |>
    mutate(
      timestamp = as.POSIXct(
        timestamp,
        format = "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC"
      )
    )
}
all_posts_b <- map_dfr(post_urls,
                     scrape_24baby_b)
all_posts_b2 <- map_dfr(post_urls2, scrape_24baby_b)
View(all_posts_b2)

###Merging both dataframes and saving them in a csv file
all_posts_24baby <- rbind(all_posts_b, all_posts_b2)
write.csv(
  all_posts_24baby,
  "24baby_centering_posts.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
