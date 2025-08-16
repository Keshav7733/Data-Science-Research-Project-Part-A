# VADER Lexicon Analysis for Around the World in 80 Days
#
# VADER (Valence Aware Dictionary and sEntiment Reasoner) is specifically
# attuned to sentiments expressed in social media, but can be adapted for
# literary text analysis.
#
# Author: VADER lexicon implementation
# Last Modified: July 2025

## Load Libraries ----

pacman::p_load(tidyverse, tidytext, stopwords, textdata)

## Load Data ----

data <- read.csv("C:\\Users\\KESHAV\\OneDrive\\Desktop\\a1918485\\2025\\Trimester 2\\Research Project A\\My Project\\data\\around_world_80_days.csv") %>%
  select(-X)

view(data)

## Enhanced Preprocessing ----
# (Optional) ensure chapter is numeric
data <- data |>
  mutate(chapter = as.integer(chapter),
         text = gsub("[^A-Za-z\\s]", " ", text))  # strip punctuation/numbers before tokenizing

tidy_book_enhanced <- data |>
  unnest_tokens(word, text, token = "words", to_lower = TRUE) |>
  filter(!is.na(word), nchar(word) > 2)

# Stop words from both sources
stop_words_en <- stopwords("en", source = "snowball")
stop_words_tidy <- tidytext::stop_words$word
all_stop_words <- unique(c(stop_words_en, stop_words_tidy))

tidy_book_clean <- tidy_book_enhanced |>
  filter(!word %in% all_stop_words) |>
  count(chapter, word, sort = TRUE)

## Build VADER-like lexicon ----
afinn <- get_sentiments("afinn")
bing  <- get_sentiments("bing")
nrc   <- get_sentiments("nrc")

vader_lexicon <- bind_rows(
  afinn |>
    mutate(vader_score = value / 5, source = "afinn") |>
    select(word, vader_score, source),
  bing  |>
    mutate(vader_score = ifelse(sentiment == "positive", 0.5, -0.5), source = "bing") |>
    select(word, vader_score, source),
  nrc |>
    filter(sentiment %in% c("positive", "negative")) |>
    mutate(vader_score = ifelse(sentiment == "positive", 0.3, -0.3), source = "nrc") |>
    select(word, vader_score, source)
) |>
  group_by(word) |>
  slice_max(abs(vader_score), n = 1, with_ties = FALSE) |>
  ungroup()

intensifiers <- c("very","really","extremely","incredibly","absolutely","completely")
negators <- c("not","no","never","none","nobody","nothing","neither","nowhere","hardly","barely","scarcely",
              "doesnt","isnt","wasnt","shouldnt","wouldnt","couldnt","wont","cant","dont")

vader_lexicon <- bind_rows(
  vader_lexicon,
  tibble(word = intensifiers, vader_score = 0.3,  source = "intensifier"),
  tibble(word = negators,     vader_score = -0.5, source = "negator")
)

## VADER Sentiment Analysis ----
vader_sentiment <- tidy_book_clean |>
  inner_join(vader_lexicon, by = "word") |>
  group_by(chapter) |>
  summarise(
    vader_score = sum(n * vader_score) / sum(n),
    vader_total_words = sum(n),
    vader_sentiment_words = n(),
    .groups = "drop"
  ) |>
  mutate(
    vader_compound = tanh(vader_score * 2),
    vader_category = case_when(
      vader_compound >=  0.05 ~ "positive",
      vader_compound <= -0.05 ~ "negative",
      TRUE ~ "neutral"
    )
  )

## Visualization ----
p1 <- ggplot(vader_sentiment, aes(x = chapter, y = vader_compound)) +
  geom_line(color = "purple", alpha = 0.8, linewidth = 1) +
  geom_point(color = "purple", size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.5, linewidth = 0.5) +
  geom_hline(yintercept = c(0.05, -0.05), linetype = "dotted", alpha = 0.3, linewidth = 0.4) +
  labs(
    title = "VADER Sentiment Analysis: Around the World in 80 Days",
    subtitle = "Compound sentiment scores by chapter",
    x = "Chapter",
    y = "VADER Compound Score"
  ) +
  theme_minimal()

print(p1)                 


### 2. VADER Sentiment Distribution
# Calculate per-chapter positive and negative word counts
chapter_sentiment_counts <- tidy_book_clean %>%
  inner_join(vader_lexicon, by = "word") %>%
  group_by(chapter) %>%
  summarise(
    positive_words = sum(n * (vader_score > 0), na.rm = TRUE),
    negative_words = sum(n * (vader_score < 0), na.rm = TRUE),
    .groups = "drop"
  )

# Add them into your main sentiment table
vader_sentiment <- vader_sentiment %>%
  left_join(chapter_sentiment_counts, by = "chapter")

# Create and print the plot
p2 <- ggplot(vader_sentiment, aes(x = chapter)) +
  geom_col(aes(y = positive_words, fill = "Positive"), alpha = 0.7) +
  geom_col(aes(y = -negative_words, fill = "Negative"), alpha = 0.7) +
  scale_fill_manual(values = c("Positive" = "green", "Negative" = "red")) +
  scale_y_continuous(labels = abs) +  # show absolute values on y-axis
  labs(
    title = "VADER Word Distribution by Chapter",
    x = "Chapter",
    y = "Word Count",
    fill = "Sentiment"
  ) +
  theme_minimal()

print(p2)



### 3. VADER Category Distribution
# Make sure vader_category exists in vader_sentiment before plotting
# (It should already be there from your earlier mutate step.)

# Create and print the plot
p3 <- ggplot(vader_sentiment, aes(x = vader_category, fill = vader_category)) +
  geom_bar(alpha = 0.8) +
  scale_fill_manual(
    values = c("positive" = "green", "negative" = "red", "neutral" = "gray")
  ) +
  labs(
    title = "VADER Sentiment Categories",
    x = "Sentiment Category",
    y = "Number of Chapters"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p3)


### 4. VADER Score vs Word Count
# Optional: ensure 'scales' is available for comma labels
# pacman::p_load(scales)

# Filter any non-finite values before plotting
vader_sentiment_plot <- vader_sentiment %>%
  filter(is.finite(vader_total_words), is.finite(vader_compound))

# Compute Pearson correlation for the subtitle
r_val <- with(vader_sentiment_plot,
              cor(vader_total_words, vader_compound, use = "complete.obs"))

p4 <- ggplot(vader_sentiment_plot, aes(x = vader_total_words, y = vader_compound)) +
  geom_point(alpha = 0.7, color = "purple") +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.8, color = "red") +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "VADER Score vs Chapter Length",
    subtitle = paste0("Pearson r = ", round(r_val, 3)),
    x = "Total Words in Chapter",
    y = "VADER Compound Score"
  ) +
  theme_minimal()

print(p4)
# ggsave("vader_score_vs_length.png", p4, width = 7.5, height = 4.5, dpi = 300)


## Display VADER Plots ----

print((p1 + p2) / (p3 + p4))

## VADER Statistical Analysis ----

cat("=== VADER SENTIMENT ANALYSIS ===\n")
cat("Total chapters analyzed:", nrow(vader_sentiment), "\n")
cat("Average VADER compound score:", round(mean(vader_sentiment$vader_compound), 3), "\n")
cat("VADER score range:", round(range(vader_sentiment$vader_compound), 3), "\n")
cat("Most positive chapter:", which.max(vader_sentiment$vader_compound), "\n")
cat("Most negative chapter:", which.min(vader_sentiment$vader_compound), "\n")

cat("\n=== VADER CATEGORY DISTRIBUTION ===\n")
category_summary <- vader_sentiment %>%
  count(vader_category) %>%
  mutate(percentage = n / sum(n) * 100)
print(category_summary)

## Top VADER Contributing Words ----

vader_top_words <- tidy_book_clean %>%
  inner_join(vader_lexicon, by = "word") %>%
  group_by(word) %>%
  summarise(
    total_count = sum(n),
    avg_vader_score = mean(vader_score),
    total_impact = total_count * abs(avg_vader_score)
  ) %>%
  arrange(desc(total_impact)) %>%
  head(20)

cat("\n=== TOP VADER CONTRIBUTING WORDS ===\n")
print(vader_top_words)

## VADER vs Other Lexicons Comparison ----

# Load results from multiple lexicon comparison
# Load results from multiple lexicon comparison
## VADER vs Other Lexicons Comparison ----

# Load results from multiple lexicon comparison
if(file.exists("multiple_lexicon_scores.csv")) {
  other_lexicons <- read.csv("multiple_lexicon_scores.csv")
  
  # Combine with VADER results
  comparison_all <- other_lexicons %>%
    left_join(vader_sentiment %>% select(chapter, vader_compound), by = "chapter") %>%
    filter(!is.na(vader_compound))
  
  # Correlation analysis
  cat("\n=== VADER CORRELATION WITH OTHER LEXICONS ===\n")
  cat("VADER vs AFINN correlation:", round(cor(comparison_all$vader_compound, comparison_all$afinn_score), 3), "\n")
  cat("VADER vs Bing correlation:", round(cor(comparison_all$vader_compound, comparison_all$bing_score), 3), "\n")
  cat("VADER vs NRC correlation:", round(cor(comparison_all$vader_compound, comparison_all$nrc_score), 3), "\n")
  
  # Comparison plot
  p5 <- ggplot(comparison_all, aes(x = chapter)) +
    geom_line(aes(y = afinn_score, color = "AFINN"), alpha = 0.7) +
    geom_line(aes(y = bing_score, color = "Bing"), alpha = 0.7) +
    geom_line(aes(y = nrc_score, color = "NRC"), alpha = 0.7) +
    geom_line(aes(y = vader_compound, color = "VADER"), alpha = 0.7, size = 1.2) +
    scale_color_manual(values = c("AFINN" = "blue", "Bing" = "red", "NRC" = "green", "VADER" = "purple")) +
    labs(title = "All Lexicons Comparison Including VADER",
         x = "Chapter",
         y = "Sentiment Score",
         color = "Lexicon") +
    theme_minimal() +
    theme(legend.position = "bottom")
  
  print(p5)
}

cat("\n=== TOP VADER CONTRIBUTING WORDS ===\n")
print(vader_top_words)

## Save VADER Results ----
write.csv(vader_sentiment, "vader_sentiment_scores.csv")



## Save VADER Results ----

write.csv(vader_sentiment, "vader_sentiment_scores.csv")
write.csv(vader_top_words, "vader_top_words.csv")
write.csv(vader_lexicon, "vader_lexicon.csv")

## Summary ----

cat("\n=== VADER ANALYSIS SUMMARY ===\n")
cat("VADER lexicon analysis completed successfully!\n")
cat("Files saved:\n")
cat("- vader_sentiment_scores.csv: VADER sentiment scores by chapter\n")
cat("- vader_top_words.csv: Top contributing words to VADER scores\n")
cat("- vader_lexicon.csv: Custom VADER-like lexicon\n")

cat("\nKey VADER Features:\n")
cat("- Compound scores normalized to [-1, 1] range\n")
cat("- Incorporates intensifiers and negators\n")
cat("- Combines multiple lexicon sources\n")
cat("- Provides sentiment categorization (positive/negative/neutral)\n")

