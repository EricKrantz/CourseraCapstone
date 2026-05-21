library(here)
library(tidyverse)
library(tidytext)
library(fst)
library(rsample) #for initial_split

# Load the data. These are the conglomeration of all twitter, news, and blogs in English. They have been preprocessed into 3-grams and 4-grams.

n1fst <- read_fst("gram1.fst")
n2fst <- read_fst("gram2.fst")
n3fst <- read_fst("gram3.fst")
n4fst <- read_fst("gram4.fst")
n5fst <- read_fst("gram5.fst")

# Next we are going to subset the data because the files are huge. We will take 2%.

ratio <- 0.01
n1 <- sample_frac(n1fst, ratio)
n2 <- sample_frac(n2fst, ratio)
n3 <- sample_frac(n3fst, ratio)
n4 <- sample_frac(n4fst, ratio)
n5 <- sample_frac(n5fst, ratio)

n5 <- n5 %>%
  arrange(desc(n))

write.fst(n1, "n1small.fst")
write.fst(n2, "n2small.fst")
write.fst(n3, "n3small.fst")
write.fst(n4, "n4small.fst")
write.fst(n5, "n5small.fst")



rm(n1, n2, n3, n4, n5)

gc()
# Sort training sets by frequency
train1 <- train1 %>%
  arrange(desc(n))

train2 <- train2 %>%
  arrange(desc(n))

train3 <- train3 %>%
  arrange(desc(n))

train4 <- train4 %>%
  arrange(desc(n))

train5 <- train5 %>%
  arrange(desc(n))


gram4 <- train4
gram3 <- train3
gram2 <- train2
gram1 <- train1
# input to the function for testing
my_words <- "my boyfriend is going to"
my_words <- tolower(my_words)
predicted_word <- pred_word(my_words)

# `stupid backoff` function to predict the next word
pred_word <- function(my_words) {
  # my_words: a character vector of words. Function will predict the next word from this input
  # gram1...gram5: datatables of words and frequency counts

  # Separate words from input
  thewords <- tail(strsplit(my_words, " ")[[1]], 4)
  word1 <- thewords[4]
  word2 <- thewords[3]
  word3 <- thewords[2]
  word4 <- thewords[1]

  # 5gram check
  res <- n5fst[n5fst$word1 == word4 & n5fst$word2 == word3 & n5fst$word3 == word2 & n5fst$word4 == word1, ]
  if (nrow(res) > 0) {
    return(res[1,]) # Highest frequency 5gram
  }

  # 4gram check
  res <- n4fst[n4fst$word1 == word3 & n4fst$word2 == word2 & n4fst$word3 == word1, ]
  if (nrow(res) > 0) {
    return(res[1,]) # Highest frequency 4gram
  }

  # 3gram check
  res <- n3fst[n3fst$word1 == word2 & n3fst$word2 == word1, ]
  if (nrow(res) > 0) {
    return(res[1,]) # Highest frequency 3gram
  }

  # 2gram check
  res <- n2fst[n2fst$word1 == word1, ]
  if (nrow(res) > 0) {
    return(res[1,]) # Highest frequency 2gram
  }

  # 1gram return work
  return(n1fst[1,]) # highest frequency single word
}


