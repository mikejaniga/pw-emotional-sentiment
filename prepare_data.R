#' @title SCWAD Data Preparation, Cleaning and Auxiliary Dictionaries
#' @description 
#' The script implements a complete text data processing pipeline:
#' 1. Downloads raw SCWAD data (test, train, trial sets).
#' 2. Combines sentence pairs into a unified text and assigns them random dates.
#' 3. Performs text cleaning (case normalization, removing punctuation and digits).
#' 4. Prepares a sentiment dictionary based on an external 'slownikWydzwieku01.csv' file.
#' 5. Generates a list of Polish stop words.
#'
#' @details 
#' Output data is saved in the 'data/' folder in CSV format:
#' - data.csv: Main text dataset.
#' - sentiment_dict.csv: Sentiment dictionary (positive/negative).
#' - stop_words.csv: List of words to filter out.

library(tidyverse)
library(lubridate)
library(stringr)

# 1. Definition of URLs for SCWAD data (as per requirement 3)
urls <- c(
  "http://git.nlp.ipipan.waw.pl/Scwad/SCWAD-CDSCorpus/raw/master/CDSCorpus/CDS_test.csv",
  "http://git.nlp.ipipan.waw.pl/Scwad/SCWAD-CDSCorpus/raw/master/CDSCorpus/CDS_train.csv",
  "http://git.nlp.ipipan.waw.pl/Scwad/SCWAD-CDSCorpus/raw/master/CDSCorpus/CDS_trial.csv"
)

# 2. Loading data
read_cds <- function(url) {
  read_tsv(url, show_col_types = FALSE)
}
full_data <- map(urls, read_cds) |> list_rbind()

# 3. Data transformation and cleaning (requirements 1, 2, 4)
set.seed(42)
data_final <- full_data |>
  mutate(
    ID = pair_ID,
    # Merging both sentences into one text
    text = str_c(sentence_A, " ", sentence_B),
    # Random date to enable filtering (requirement 5)
    date = as.Date("2023-01-01") + days(sample(0:700, n(), replace = TRUE)),
    # Type - NLI relationship type (entailment, neutral, contradiction)
    type = entailment_judgment
  ) |>
  select(ID, text, date, type) |>
  mutate(
    # TEXT CLEANING using the stringr package (requirements 1 and 4)
    text = str_to_lower(text),                          # Convert to lowercase
    text = str_remove_all(text, "[[:punct:]]"),         # Remove punctuation marks
    text = str_remove_all(text, "[[:digit:]]"),         # Remove digits
    text = str_squish(text)                             # Remove double spaces
  )

# Create target folder if it doesn't exist
if (!dir.exists("data")) dir.create("data")

# Save main data file
write_csv(data_final, "data/data.csv")

# 4. Professional sentiment dictionary for Polish (requirement 6)
# Loading local slownikWydzwieku01.csv file
# Structure: word, part_of_speech, metrics..., score (6th column)
slownik_path <- "data/slownikWydzwieku01.csv"

sentiment_dict <- read_delim(
    slownik_path, 
    delim = "\t", 
    col_names = c("word", "pos", "m1", "m2", "m3", "score"),
    show_col_types = FALSE
  ) |>
  mutate(
    sentiment = case_when(
      score > 0 ~ "positive",
      score < 0 ~ "negative",
      TRUE ~ "neutral"
    )
  ) |>
  filter(sentiment != "neutral") |>
  select(word, sentiment) |>
  distinct(word, .keep_all = TRUE)

write_csv(sentiment_dict, "data/sentiment_dict.csv")

# 5. List of Polish stop words
stop_words_pl <- tibble(
  word = c("i", "a", "w", "z", "na", "do", "o", "u", "za", "po", "ze", "od", "dla", 
           "się", "jest", "są", "nie", "tak", "że", "jak", "to", "co", "też", "ale", 
           "tym", "czy", "był", "była", "jego", "jej", "ich")
)
write_csv(stop_words_pl, "data/stop_words.csv")
