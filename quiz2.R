library(here)
library(tidyverse)
#library(tm)
library(tidytext)
library(fst)

samp_size = 1.0

di <- list.files(here("Data/en_US"))

blog <- read_lines(here("Data/en_US", di[1]), skip_empty_rows = TRUE) %>%
  as_tibble() %>%
  slice_sample(prop = samp_size)

twit <- read_lines(here("Data/en_US", di[3]), skip_empty_rows = TRUE) %>%
  as_tibble() %>%
  slice_sample(prop = samp_size)

news <- read_lines(here("Data/en_US", di[2]), skip_empty_rows = TRUE) %>%
  as_tibble() %>%
  slice_sample(prop = samp_size)

all <- rbind(blog, news, twit)

rm(di, blog, twit, news)
gc()


gram1 <- all %>%
  unnest_tokens(gram, value, token = "ngrams", n = 1) %>%
  # Separate the bigram into two columns: word1 and word2
  separate(gram, c("word1"), sep = " ") %>%
  # Filter out stop words from BOTH columns
  # filter(!word1 %in% stop_words$word,
  #        !word2 %in% stop_words$word,
  #        !word3 %in% stop_words$word) %>%
  # Filter out numbers from BOTH columns using regex
  filter(!str_detect(word1, "\\d")) %>%
  count(word1, sort = TRUE)
# Unite them back into a single 'gram' column

write_fst(gram1, "gram1.fst")

gram2 <- all %>%
  unnest_tokens(gram, value, token = "ngrams", n = 2) %>%
  # Separate the bigram into two columns: word1 and word2
  separate(gram, c("word1", "word2"), sep = " ") %>%
  # Filter out stop words from BOTH columns
  # filter(!word1 %in% stop_words$word,
  #        !word2 %in% stop_words$word,
  #        !word3 %in% stop_words$word) %>%
  # Filter out numbers from BOTH columns using regex
  filter(!str_detect(word1, "\\d"),
         !str_detect(word2, "\\d")) %>%
  count(word1, word2, sort = TRUE)
# Unite them back into a single 'gram' column

write_fst(gram2, "gram2.fst")

gram3 <- all %>%
  unnest_tokens(gram, value, token = "ngrams", n = 3) %>%
  # Separate the bigram into two columns: word1 and word2
  separate(gram, c("word1", "word2", "word3"), sep = " ") %>%
  # Filter out stop words from BOTH columns
  # filter(!word1 %in% stop_words$word,
  #        !word2 %in% stop_words$word,
  #        !word3 %in% stop_words$word) %>%
  # Filter out numbers from BOTH columns using regex
  filter(!str_detect(word1, "\\d"),
         !str_detect(word2, "\\d"),
         !str_detect(word3, "\\d")) %>%
  count(word1, word2, word3, sort = TRUE)
  # Unite them back into a single 'gram' column

saveRDS(gram3, "gram3.rds")
  # unite(gram, word1, word2, word3, sep = " ")

gram5 <- all %>%
  unnest_tokens(gram, value, token = "ngrams", n = 5) %>%
  # Separate the bigram into two columns: word1 and word2
  separate(gram, c("word1", "word2", "word3", "word4", "word5"), sep = " ") %>%
  # Filter out stop words from BOTH columns
  # filter(!word1 %in% stop_words$word,
  #        !word2 %in% stop_words$word,
  #        !word3 %in% stop_words$word) %>%
  # Filter out numbers from BOTH columns using regex
  filter(!str_detect(word1, "\\d"),
         !str_detect(word2, "\\d"),
         !str_detect(word3, "\\d"),
         !str_detect(word4, "\\d"),
         !str_detect(word5, "\\d")) %>%
  count(word1, word2, word3, word4, word5, sort = TRUE)
# Unite them back into a single 'gram' column

write_fst(gram5, "gram5.fst")

# unite(gram, word1, word2, word3, sep = " ")

# # trigram_counts <- news_3gram %>%
# #   separate(gram, c("word1", "word2", "word3"), sep = " ") %>%
# #   count(word1, word2, word3, sort = TRUE)
#
# gram4 <- all %>%
#   unnest_tokens(gram, value, token = "ngrams", n = 4) %>%
#   # Separate the bigram into two columns: word1 and word2
#   separate(gram, c("word1", "word2", "word3", "word4"), sep = " ") %>%
#   # Filter out stop words from BOTH columns
#   # filter(!word1 %in% stop_words$word,
#   #        !word2 %in% stop_words$word,
#   #        !word3 %in% stop_words$word) %>%
#   # Filter out numbers from BOTH columns using regex
#   filter(!str_detect(word1, "\\d"),
#          !str_detect(word2, "\\d"),
#          !str_detect(word3, "\\d"),
#          !str_detect(word4, "\\d")) %>%
#   count(word1, word2, word3, word4, sort = TRUE)
#
# saveRDS(gram4, "gram4.rds")
# # unite(gram, word1, word2, word3, sep = " ")

prediction <- gram4 %>%
  filter(word1 == "a", word2 == "case", word3 == "of")

prediction <- gram4 %>%
  filter(word1 == "would", word2 == "mean", word3 == "the")

prediction <- gram4 %>%
  filter(word1 == "make", word2 == "me", word3 == "the")

prediction <- gram4 %>%
  filter(word1 == "struggling", word2 == "but", word3 == "the")

prediction <- gram3 %>%
  filter(word1 == "struggling", word2 == "but")

prediction <- gram4 %>%
  filter(word1 == "date", word2 == "at", word3 == "the")

prediction <- gram4 %>%
  filter(word1 == "be", word2 == "on", word3 == "my")

prediction <- gram4 %>%
  filter(word1 == "in", word2 == "quite", word3 == "some")

prediction <- gram4 %>%
  filter(word1 == "with", word2 == "his", word3 == "little")

prediction <- gram4 %>%
  filter(word1 == "faith", word2 == "during", word3 == "the")

prediction <- gram4 %>%
  filter(word1 == "you", word2 == "must", word3 == "be")

