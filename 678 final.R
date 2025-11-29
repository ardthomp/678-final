# Note: I used AI to assist with parts of this code

library(httr)
library(jsonlite)
library(dplyr)
library(lubridate)
library(purrr)
library(tibble)
library(stringr)
library(ggplot2)
library(gt)

# Function: Reddit search for a phrase in a subreddit

reddit_search <- function(phrase, subreddit) {
  base_url <- paste0("https://www.reddit.com/r/", subreddit, "/search.json")
  after <- NULL
  out <- list()
  
  repeat {
    params <- list(
      q = phrase,
      restrict_sr = "on",
      sort = "new",
      t = "all",      # <-- ALL-TIME SEARCH
      limit = 100,
      after = after
    )
    
    res <- GET(
      base_url,
      query = params,
      add_headers("User-Agent" = "Mozilla/5.0 (R scraper)")
    )
    stop_for_status(res)
    
    json <- content(res, as = "parsed")
    posts <- json$data$children
    if (length(posts) == 0) break
    
    batch <- map_dfr(posts, function(x) {
      d <- x$data
      tibble(
        subreddit    = subreddit,
        id           = d$id,
        title        = d$title %||% "",
        selftext     = d$selftext %||% "",
        created_utc  = d$created_utc,
        created_time = as_datetime(d$created_utc),
        url          = paste0("https://www.reddit.com", d$permalink)
      )
    })
    
    out[[length(out) + 1]] <- batch
    after <- json$data$after
    if (is.null(after)) break
  }
  
  bind_rows(out)
}

# Subreddits to search (ALL-TIME in each of these)
subs <- c(
  "Parenting", "daddit", "SingleParents", "NewParents",
  "beyondthebump", "parentsofmultiples", "Parents",
  "raisingkids", "mommit"
)

# Collect "tummy time" posts
tummy_phrase <- '"tummy time"'
tummy_all <- map_dfr(subs, ~ reddit_search(tummy_phrase, .x))

# Combine title + selftext into one analysis field
tummy_all <- tummy_all %>%
  mutate(text = paste(title, selftext, sep = " "))

# BABY RESISTANCE PATTERNS (used AI for help creating this search protocol)
baby_resistance_patterns <- c(
  "baby\\s+hates",
  "my\\s+baby\\s+hates",
  "he\\s+hates",
  "she\\s+hates",
  "hates\\s+tummy\\s+time",
  "hate\\s+being\\s+on\\s+(their|his|her)\\s+stomach",
  "cries\\s+.*tummy\\s+time",
  "crying\\s+.*tummy\\s+time",
  "screams\\s+.*tummy\\s+time",
  "refuse[s]?\\s+.*tummy\\s+time",
  "won'?t\\s+do\\s+tummy\\s+time",
  "won'?t\\s+tolerate",
  "won'?t\\s+stay\\s+on",
  "struggle[s]?\\s+with\\s+tummy\\s+time",
  "dislike[s]?\\s+tummy\\s+time",
  "doesn'?t\\s+like\\s+tummy\\s+time",
  "gets\\s+upset\\s+.*tummy\\s+time",
  "only\\s+lasts\\s+a\\s+few\\s+seconds"
)

baby_pattern <- regex(paste(baby_resistance_patterns, collapse = "|"), ignore_case = TRUE)

tummy_all <- tummy_all %>%
  mutate(baby_resists = str_detect(text, baby_pattern))

# DETECT CONTRAST CARD POSTS
contrast_patterns <- c(
  "contrast\\s+cards?",
  "high\\s+contrast\\s+cards?",
  "high-contrast",
  "black\\s+and\\s+white\\s+cards?",
  "bw\\s+cards?",
  "visual\\s+cards",
  "flash\\s+cards\\s+black",
  "contrast\\s+toys?",
  "high\\s+contrast\\s+images?"
)

contrast_pattern <- regex(paste(contrast_patterns, collapse = "|"), ignore_case = TRUE)

tummy_all <- tummy_all %>%
  mutate(contrast_cards = str_detect(text, contrast_pattern))

# SENTIMENT CLASSIFICATION
positive_patterns <- c(
  "loves?\\s+tummy\\s+time",
  "started\\s+liking",
  "improved",
  "getting\\s+better",
  "helped",
  "made\\s+a\\s+difference",
  "enjoys?\\s+it",
  "success",
  "progress"
)

negative_patterns <- c(
  "hate[s]?",
  "cry(ing)?",
  "scream(ing)?",
  "upset",
  "struggle[s]?",
  "difficult",
  "hard\\s+time",
  "won'?t",
  "refuse[s]?"
)

positive_re <- regex(paste(positive_patterns, collapse = "|"), ignore_case = TRUE)
negative_re <- regex(paste(negative_patterns, collapse = "|"), ignore_case = TRUE)

tummy_all <- tummy_all %>%
  mutate(
    sentiment = case_when(
      str_detect(text, positive_re) ~ "positive",
      str_detect(text, negative_re) ~ "negative",
      TRUE ~ "neutral"
    )
  )

# SUMMARY 1: BABY RESISTANCE
baby_resistance_summary <- tummy_all %>%
  summarise(
    total_posts = n(),
    resistance_posts = sum(baby_resists),
    percent_resistance = round(100 * resistance_posts / total_posts, 1)
  )
cat("\nAll-time baby resistance summary:\n")
print(baby_resistance_summary)

# SUMMARY 2: CONTRAST CARDS
contrast_summary <- tummy_all %>%
  summarise(
    total_posts = n(),
    contrast_posts = sum(contrast_cards),
    percent_contrast = round(100 * contrast_posts / total_posts, 1)
  )
cat("\nAll-time contrast card summary:\n")
print(contrast_summary)

# SUMMARY 3: SENTIMENT DIFFERENCES
sentiment_compare <- tummy_all %>%
  mutate(group = ifelse(contrast_cards, "contrast_card_posts", "general_tummy_time")) %>%
  group_by(group, sentiment) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(group) %>%
  mutate(percent = round(100 * count / sum(count), 1))

cat("\nAll-time sentiment comparison (contrast vs general):\n")
print(sentiment_compare)

# VISUALIZATION 1: SENTIMENT COMPARISON BAR CHART
ggplot(sentiment_compare, aes(x = group, y = percent, fill = sentiment)) +
  geom_col(position = "dodge") +
  labs(
    title = "Sentiment Comparison: Contrast-Card vs General Tummy-Time Posts (All-Time)",
    x = "Post Type",
    y = "Percent"
  ) +
  theme_minimal()

# VISUALIZATION 2: BABY RESISTANCE BY CONTRAST CARD USAGE
resistance_plot_data <- tummy_all %>%
  mutate(group = ifelse(contrast_cards, "contrast_card_posts", "general_tummy_time")) %>%
  group_by(group) %>%
  summarise(
    baby_resists = sum(baby_resists),
    no_resist = n() - sum(baby_resists)
  ) %>%
  tidyr::pivot_longer(cols = c(baby_resists, no_resist),
                      names_to = "type", values_to = "count") %>%
  mutate(type = recode(type,
                       baby_resists = "Baby Resistance",
                       no_resist = "No Resistance"))

ggplot(resistance_plot_data, aes(x = group, y = count, fill = type)) +
  geom_col(position = "fill") +
  labs(
    title = "Baby Resistance in Contrast-Card vs General Tummy-Time Posts (All-Time)",
    x = "Post Type",
    y = "Proportion"
  ) +
  theme_minimal()

# EXAMPLE CONTRAST-CARD POSTS
contrast_examples <- tummy_all %>%
  filter(contrast_cards) %>%
  select(subreddit, title, created_time, url) %>%
  head(20)

cat("\nExamples of contrast-card posts:\n")
print(contrast_examples)

# Do parents tend to bring up contrast cards when baby hates tummy time?
cat("\nAll-time cross-tab of contrast cards by baby resistance:\n")
print(table(tummy_all$contrast_cards, tummy_all$baby_resists))

# Build resistance_df for pretty table
resistance_df <- table(
  contrast_cards = tummy_all$contrast_cards,
  baby_resists   = tummy_all$baby_resists
) %>%
  as.data.frame() %>%
  mutate(
    contrast_cards = as.logical(as.character(contrast_cards)),
    baby_resists   = as.logical(as.character(baby_resists))
  ) %>%
  mutate(
    contrast_cards = ifelse(contrast_cards,
                            "Contrast Cards Mentioned",
                            "No Contrast Cards Mentioned"),
    baby_resists   = ifelse(baby_resists,
                            "Baby Resists Tummy Time",
                            "No Baby Resistance")
  )

# Build tidy data with correct proportions
pretty_resistance <- resistance_df %>%
  group_by(contrast_cards) %>%
  mutate(
    Percent = Freq / sum(Freq)
  ) %>%
  ungroup() %>%
  rename(
    `Baby Resistance` = baby_resists,
    Count             = Freq,
    Group             = contrast_cards
  ) %>%
  select(Group, `Baby Resistance`, Count, Percent)

# Make the table pretty with gt 
pretty_resistance_for_gt <- pretty_resistance %>%
  mutate(
    Group = factor(
      Group,
      levels = c("No Contrast Cards Mentioned", "Contrast Cards Mentioned")
    )
  ) %>%
  arrange(Group, `Baby Resistance`)

pretty_resistance_for_gt %>%
  gt(rowname_col = "Baby Resistance", groupname_col = "Group") %>%
  tab_header(
    title    = "Baby Resistance With vs Without Contrast Cards",
    subtitle = "Comparison among Reddit tummy time posts across all years available"
  ) %>%
  cols_label(
    Count   = "Count",
    Percent = "Percent (%)"
  ) %>%
  fmt_percent(
    columns  = Percent,
    decimals = 1
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_row_groups()
  )
