###Results analysis
result1 <- read_delim("analysis_LLM_online_CP_vers5.csv", delim = ",", locale = locale(encoding = "UTF-8"))
head(result1)


###Graph for the count of posts per category
library(ggplot2)
ggplot(result1_1, aes(x=forcats::fct_infreq(Category), fill = Category))+
  geom_bar(fill="#f11233", alpha=.6, width=.4)+
  labs(
    title = "Distribution of the posts over the categories",
    x = "",
    y = "Number of posts"
  ) +
  theme(legend.position="none") +
  coord_flip()


###Creating a wordcloud with the descriptions of the facilitators and barriers 
library(wordcloud2)
library(tidytext)       
library(tm)            
library(ggwordcloud)
library(dplyr)
result1_1 <- result1_1|> filter(!is.na(facilitator_or_barrier_description))
my_stopwords <- c(stopwords("en"),   # the built‑in English stop‑words from tm
                  "too", "cp")   # add any domain‑specific stop‑words
tidy_words <- result1_1 %>%
  select(facilitator_or_barrier_description, Category) %>%
  unnest_tokens(word, facilitator_or_barrier_description) %>%
  filter(!str_detect(word, "^[0-9]+$")) %>%
  filter(!word %in% my_stopwords) %>%
  count(Category, word, sort = TRUE)

###Wordcloud for the full dataset
wordcloud_full <- tidy_words %>%
  group_by(word) %>%                # collapse across categories
  summarise(freq = sum(n), .groups = "drop") %>%
  arrange(desc(freq))
wordcloud_full
# ---- Interactive version (wordcloud2) ----
wordcloud2(wordcloud_full, size = 0.8, color = "random-dark")
# ---- Static version (ggwordcloud) ----
ggplot(wordcloud_full, aes(label = word, size = freq)) +
  geom_text_wordcloud(area_corr = TRUE, colour = "darkblue") +
  scale_size_area(max_size = 15) +
  theme_minimal() +
  labs(title = "Word Cloud – All Descriptions")

###Wordcloud per category
ggplot(tidy_words, aes(label = word, size = n, colour = Category)) +
  geom_text_wordcloud(area_corr = TRUE) +
  scale_size_area(max_size = 12) +
  facet_wrap(~ Category, ncol = 2) +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(title = "Word Clouds by Category")
categories <- unique(tidy_words$Category)
for (cat in categories) {
  cat_data <- tidy_words %>%
    filter(Category == cat) %>%
    select(word, freq = n) %>%
    arrange(desc(freq))
  wc <- wordcloud2(cat_data, size = 0.8, color = 'maroon')
  htmlwidgets::saveWidget(wc, file = paste0("wordcloud_", cat, ".html"))
}
make_wc_plot <- function(cat_name, data,
                         max_words = 200,
                         palette   = "Dark2",
                         base_size = 12) {
  cat_data <- data %>% 
    filter(Category == cat_name) %>% 
    top_n(max_words, n) %>% 
    arrange(desc(n))
  ggplot(cat_data,
         aes(label = word, size = n, colour = Category)) +
    geom_text_wordcloud(area_corr = TRUE, rm_outside = TRUE) +
    scale_size_area(max_size = 15) +
    scale_colour_brewer(palette = palette) +
    theme_minimal(base_size = base_size) +
    theme(legend.position = "none",
          plot.title = element_text(hjust = 0.5, face = "bold")) +
    labs(title = paste0("Category: ", cat_name))
}

### Export loop (PNG + PDF)
out_dir   <- "wordclouds"
dir.create(out_dir, showWarnings = FALSE)
png_dpi   <- 300
png_w     <- 10   # inches
png_h     <- 8
pdf_w     <- 10
pdf_h     <- 8
categories <- sort(unique(tidy_words$Category))
for (cat in categories) {
  p <- make_wc_plot(cat_name = cat,
                    data      = tidy_words,
                    max_words = 250,
                    palette   = "Set1")
  #PNG
  png_file <- file.path(out_dir,
                        sprintf("wordcloud_%s.png", cat))
  ggsave(filename = png_file,
         plot     = p,
         width    = png_w,
         height   = png_h,
         dpi      = png_dpi,
         units    = "in",
         device   = "png")
  #PDF
  pdf_file <- file.path(out_dir,
                        sprintf("wordcloud_%s.pdf", cat))
  ggsave(filename = pdf_file,
         plot     = p,
         width    = pdf_w,
         height   = pdf_h,
         units    = "in",
         device   = "pdf")
  
  message("✅ Saved ", png_file, " & ", pdf_file)
}
### Frequencies
# Sorted overall or within each category
library(tidyr)
library(writexl)

freq_pct_long <- tidy_words %>%
  group_by(Category) %>%
  mutate(
    category_total = sum(n),
    pct            = (n / category_total) * 100,
    pct_label      = sprintf("%.1f%%", pct)
  ) %>%
  ungroup() %>%
  arrange(Category, desc(n), word)
freq_pct_long

#Create a table with the frequencies
label_table_wide <- freq_pct_long %>%
  mutate(cell = sprintf("%d (%.1f%%)", n, pct)) %>%
  select(word, Category, cell) %>%
  pivot_wider(
    names_from  = Category,
    values_from = cell,
    values_fill = "0 (0.0%)"
  )
label_table_wide


#Write an excel file
write_xlsx(label_table_wide, file.path(out_dir, "word_frequency_by_matrix.xlsx"))
write_xlsx(freq_pct_long, file.path(out_dir, "word_frequency_by_category.xlsx"))
