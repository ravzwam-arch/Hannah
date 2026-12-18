library(tidyverse)
library(rvest)
library(httr2)
library(dplyr)
library(stringr)
library(purrr)
library(tibble)

###Babybytes had only one topic concerning centering, so only one page to scrape
###Url page centering topic
url <- "https://www.babybytes.nl/Forum/Categorie/v-a/verloskundige-kiezen"
page <- read_html(url)

###Extract username, timestamp and text of main post
info_main <- page|>
  html_element(".box.shadow.no-margin .inner")

username_main <- info_main|>
  html_element(".info .left span[itemprop='author']")|>
  html_text2()

text_main <-info_main|>
  html_element("p")|> 
  html_text2()
print(text_main)

timestamp_main <- info_main|>
  html_element(xpath = "//nobr//*[contains(@class, 'fa-clock-o')]/following-sibling::text()[1]"
  )|>
  html_text2()

Main_post <- tibble(username = username_main,
       timestamp = timestamp_main,
       text = text_main,
       url = url)
###Extract username, text and timestamps of the posts
info <- page|>
  html_elements(".message-list__info")

username <- info |>
  html_elements("a") |>
  html_text2()

timestamp <- info |>
  html_elements("time") |>
  html_text2()

text <- page |>
  html_elements(".message-list__message") |>
  html_text2()|>
  (\(x) x[nzchar(trimws(x))])()

Comment_posts <- tibble(
  username = username,
  timestamp = timestamp,
  text = text,
  url = url)

###Combine the main post woth the other posts
all_posts_babybytes <- rbind(Main_post, Comment_posts)
write.csv(
  all_posts_babybytes,
  "babybytes_centering_posts.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
