library(here)
library(tidyverse)
library(tm)

di <- list.files(here("Data/en_US"))

# Load datasets
blog <- read_lines(here("Data/en_US", di[1]), skip_empty_rows = TRUE)
twit <- read_lines(here("Data/en_US", di[3]), skip_empty_rows = TRUE)
news <- read_lines(here("Data/en_US", di[2]), skip_empty_rows = TRUE)

#Create Corpus
docs <- Corpus(DirSource(here(“C:/Users/Kailash/Documents/TextMining”))

# sample the char vector
twit <- sample(twit, size = length(twit)/10)
my_corpus <- VCorpus(VectorSource(twit))



# sample down
l <- nrow(twit)
twit100 <- twit[sample(1:l, size = l/100), ]
my_corpus <- VCorpus(VectorSource(twit))


# Convert to tibble and count characters in each record
twit <- as_tibble(twit) %>%
  mutate(nchar = nchar(value))

blog <- as_tibble(blog) %>%
  mutate(nchar = nchar(value))

news <- as_tibble(news) %>%
  mutate(nchar = nchar(value))

# find max characters of all the records
max(blog$nchar)
max(news$nchar)
max(twit$nchar)

# do some regex
l <- nrow(twit)
twit10 <- twit[sample(1:l, size = l/100), ]
twit <- twit %>%
  mutate(love = str_detect(value, "love"),
         hate = str_detect(value, "hate"))

sum(twit10$love) / sum(twit10$hate)

twit[str_detect(twit$value, "A computer once beat me at chess, but it was no match for me at kickboxing"), ]

