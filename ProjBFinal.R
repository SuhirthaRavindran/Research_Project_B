# Research Project B Final Code

## Install necessary packages ----
install.packages("pacman")
install.packages("reticulate")

pacman::p_load(tidyverse, gutenbergr, tidytext, ggwordcloud, topicmodels, dplyr, stringr, tidyr, text2vec)
pacman::p_load(reshape2, zoo, igraph, ggraph, textstem, textdata, syuzhet, lexicon, vader, ggplot2, dtw)
pacman::p_load(tibble, tokenizers, stringr, reticulate)

reticulate::install_miniconda()

# Create and configure Python environment
conda_create("r-bert", packages = "python=3.10")
conda_install("r-bert", packages = c("transformers", "torch"), pip = TRUE)

## Download books from Project Gutenberg ----

# Treasure Island
ti_book_og <- gutenberg_download(27780, mirror = "http://mirror.csclub.uwaterloo.ca/gutenberg/")
ti_book_og <- ti_book_og %>% select(-gutenberg_id)

# Adventures of Huckleberry Finn
ahf_book_og <- gutenberg_download(7100)
ahf_book_og <- ahf_book_og %>% select(-gutenberg_id)

# A Journey to the Centre of the Earth
jce_book_og <- gutenberg_download(18857, mirror = "http://mirror.csclub.uwaterloo.ca/gutenberg/")
jce_book_og <- jce_book_og %>% select(-gutenberg_id)

# The Jungle Book
j_book_og <- read_lines("https://www.gutenberg.org/files/35997/35997-0.txt")
j_book_og <- tibble(text = j_book_og)

# King Solomon’s Mines
ksm_book_og <- gutenberg_download(2166, mirror = "http://mirror.csclub.uwaterloo.ca/gutenberg/")
ksm_book_og <- ksm_book_og %>% select(-gutenberg_id)

# Remove header and footer
ti_book <- ti_book_og %>% slice(236:n())
ahf_book <- ahf_book_og %>% slice(41:n())
jce_book <- jce_book_og %>% slice(114:n())
j_book <- j_book_og %>% slice(235:5847)
ksm_book <- ksm_book_og %>% slice(155:n())

j_book <- j_book %>% filter(!str_detect(text, "(?i)^\\s*\\[\\s*illustration"))

j_book <- j_book[-837, ]
j_book <- j_book[-1857, ]
j_book <- j_book[-2606, ]
j_book <- j_book[-3381, ]
j_book <- j_book[-4052, ]
j_book <- j_book[-4793, ]

## Function to clean and tokenise text ----
clean_book <- function(book, title) {
  replacements <- c(
    "\\bi'm\\b" = "i am", 
    "\\byou're\\b" = "you are", 
    "\\bhe's\\b"   = "he is",
    "\\bshe's\\b"   = "she is",
    "\\bit's\\b"   = "it is",
    "\\bwe're\\b"   = "we are",
    "\\bthey're\\b"   = "they are",
    "\\bi've\\b" = "i have",
    "\\byou've\\b" = "you have",
    "\\bwe've\\b" = "we have",
    "\\bthey've\\b" = "they have",
    "\\bi'd\\b" = "i would", 
    "\\bwasn't\\b" = "was not",
    "\\bhadn't\\b" = "had not",
    "\\bhaven't\\b" = "have not",
    "\\bwouldn't\\b" = "would not", 
    "\\bdoesn't\\b" = "does not", 
    "\\bcan't\\b" = "can not",
    "\\bshouldn't\\b" = "should not",
    "\\blet's\\b" = "let us",
    "\\bthere's\\b" = "there is",
    "\\bwhat's\\b" = "what is", 
    "\\bhow's\\b" = "how is", 
    "\\bwarn't\\b" = "it was not", 
    "\\byou'd\\b" = "you would", 
    "\\bhe'd\\b"   = "he would", 
    "\\bshe'd\\b" = "she would",
    "\\bwe'd\\b"   = "we would", 
    "\\bthey'd\\b"   = "they would", 
    "\\bi'll\\b" = "i will", 
    "\\byou'll\\b" = "you will", 
    "\\bhe'll\\b" = "he will", 
    "\\bshe'll\\b" = "she will", 
    "\\bwe'll\\b" = "we will", 
    "\\bthey'll\\b" = "they will", 
    "\\bisn't\\b" = "is not", 
    "\\bweren't\\b" = "were not", 
    "\\bhasn't\\b" = "has not",
    "\\bwon't\\b" = "will not",
    "\\bdon't\\b" = "do not",
    "\\bdidn't\\b" = "did not", 
    "\\bcouldn't\\b" = "could not",
    "\\bmustn't\\b" = "must not",
    "\\bthat's\\b" = "that is",
    "\\bwho's\\b" = "who is",
    "\\bwhere's\\b" = "where is",
    "\\baren't\\b" = "are not",
    "\\b'em\\b" = "them", 
    "\\bem\\b" = "them",
    "\\bain't\\b" = "am not", 
    "\\bdat\\b" = "that", 
    "\\bax\\b" = "ask",
    "\\bde\\b" = "the", 
    "\\bthy\\b" = "you", 
    "\\bthou\\b" = "your", 
    "\\bye\\b" = "you",
    "\\bper'aps\\b" = "perhaps",
    "\\ben\\b" = "and",
    "\\bole\\b" = "old",
    "\\ban\\b" = "and",
    "\\bdat\\b" = "that",
    "\\bdem\\b" = "them",
    "\\bdese\\b" = "these",
    "\\bdose\\b" = "those",
    "\\bdis\\b" = "this",
    "\\bdidnt\\b" = "did not",
    "\\bdont\\b" = "do not",
    "\\b'cause\\b" = "because",
    "\\byer\\b" = "your",
    "\\byou's\\b" = "you are",
    "\\bmo'\\b" = "more",
    "\\bwuz\\b" = "was",
    "\\bsez\\b" = "says",
    "\\bgimme\\b" = "give me",
    "\\blemme\\b" = "let me",
    "\\bgwyne\\b" = "going to",
    "\\bkase\\b" = "because",
    "\\bmars\\b" = "master",
    "\\bmisto\\b" = "mister",
    "\\bsho'\\b" = "sure",
    "\\bspec\\b" = "expect",
    "\\b'm\\b" = "am",
    "\\b'bout\\b" = "about",
    "\\bbout\\b" = "about",
    "\\bdey\\b" = "they",
    "\\bsich\\b" = "such",
    "\\btaint\\b" = "it is not",
    "\\btain't\\b" = "it is not",
    "\\btwas\\b" = "it was",
    "\\btwarnt\\b" = "it was not",
    "\\byo'\\b" = "your",
    "\\b'lowed\\b" = "allowed",
    "\\bcap'n\\b" = "captain"
  )
  book %>%
    # Lowercasing
    mutate(text = str_to_lower(text)) %>%
    # Replace curly quotes and accent marks
    mutate(text = str_replace_all(text, "[‘’´`]", "'")) %>%
    # Replace dash-like punctuation with spaces (e.g. "mowgli--for" → "mowgli for")
    mutate(text = str_replace_all(text, "[-–—]+", " ")) %>%
    # Remove contractions
    mutate(text = reduce(names(replacements),
                         .init = text, 
                         ~ str_replace_all(.x, .y, replacements[[.y]]))) %>% 
    # Fix possessives like "mowgli's" → "mowgli"
    mutate(text = str_replace_all(text, "\\b(\\w+)'s\\b", "\\1"))  %>%
    # Remove special characters and numbers
    mutate(text = str_replace_all(text, "[^a-z\\s]", "")) %>%
    # Remove Roman numerals
    mutate(text = str_remove_all(text, "\\b(?i)(?=[mdclxvi])m{0,4}(cm|cd|d?c{0,3})(xc|xl|l?x{0,3})(ix|iv|v?i{0,3})\\b")) %>%
    unnest_tokens(word, text) %>%
    # Lemmatization
    mutate(word = lemmatize_words(word)) %>%
    anti_join(stop_words, by = "word") %>%
    # Remove common non-informative words
    filter(!word %in% c("said", "chapter", "illustration", "oclock", "ah", "ye", "illustrate", "ha")) %>% 
    mutate(book = title)
}



## Cleaning books (Applying cleaning function) ----

ti_book_clean <- clean_book(ti_book, "Treasure Island")
ahf_book_clean <- clean_book(ahf_book, "Adventures of Huckleberry Finn")
jce_book_clean <- clean_book(jce_book, "A Journey to the Centre of the Earth")
j_book_clean <- clean_book(j_book, "The Jungle Book")
ksm_book_clean <- clean_book(ksm_book, "King Solomon’s Mines")

books_cleaned <- list(
  clean_book(ti_book, "Treasure Island"),
  clean_book(ahf_book, "Adventures of Huckleberry Finn"),
  clean_book(jce_book, "A Journey to the Centre of the Earth"),
  clean_book(j_book, "The Jungle Book"),
  clean_book(ksm_book, "King Solomon’s Mines")
) %>% bind_rows()

## Set theme ----
theme_set(theme_bw())

## Zipf's Law Analysis ----

# 1 Treasure Island
freq_by_rank <- ti_book_clean %>%
  count(word, sort = TRUE) %>%
  mutate(rank = row_number(), term_frequency=n/sum(n))
ggplot(freq_by_rank, aes(rank, term_frequency)) +
  geom_line(linewidth=1.1, alpha=0.8) +
  scale_x_log10() +
  scale_y_log10() +
  labs(x="Rank", y="Term Frequency") +
  theme(
    axis.title.x = element_text(size = 16),  # increase x-axis label size
    axis.title.y = element_text(size = 16)   # increase y-axis label size
  )

freq_by_rank
lm(log10(term_frequency) ~ log10(rank), data = freq_by_rank)

# 2 Adventures of Huckleberry Finn
freq_by_rank <- ahf_book_clean %>%
  count(word, sort = TRUE) %>%
  mutate(rank = row_number(), term_frequency=n/sum(n))
ggplot(freq_by_rank, aes(rank, term_frequency)) +
  geom_line(linewidth=1.1, alpha=0.8) +
  scale_x_log10() +
  scale_y_log10() +
  labs(x="Rank", y="Term Frequency") +
  theme(
    axis.title.x = element_text(size = 16),  # increase x-axis label size
    axis.title.y = element_text(size = 16)   # increase y-axis label size
  )
freq_by_rank
lm(log10(term_frequency) ~ log10(rank), data = freq_by_rank)

# 3 A Journey to the Centre of the Earth
freq_by_rank <- jce_book_clean %>%
  count(word, sort = TRUE) %>%
  mutate(rank = row_number(), term_frequency=n/sum(n))
ggplot(freq_by_rank, aes(rank, term_frequency)) +
  geom_line(linewidth=1.1, alpha=0.8) +
  scale_x_log10() +
  scale_y_log10() +
  labs(x="Rank", y="Term Frequency") +
  theme(
    axis.title.x = element_text(size = 16),  # increase x-axis label size
    axis.title.y = element_text(size = 16)   # increase y-axis label size
  )
freq_by_rank
lm(log10(term_frequency) ~ log10(rank), data = freq_by_rank)

# 4 The Jungle Book
freq_by_rank <- j_book_clean %>%
  count(word, sort = TRUE) %>%
  mutate(rank = row_number(), term_frequency=n/sum(n))
ggplot(freq_by_rank, aes(rank, term_frequency)) +
  geom_line(linewidth=1.1, alpha=0.8) +
  scale_x_log10() +
  scale_y_log10() +
  labs(x="Rank", y="Term Frequency")+
  theme(
    axis.title.x = element_text(size = 16),  # increase x-axis label size
    axis.title.y = element_text(size = 16)   # increase y-axis label size
  )
freq_by_rank
lm(log10(term_frequency) ~ log10(rank), data = freq_by_rank)

# 5 King Solomon’s Mines
freq_by_rank <- ksm_book_clean %>%
  count(word, sort = TRUE) %>%
  mutate(rank = row_number(), term_frequency=n/sum(n))
ggplot(freq_by_rank, aes(rank, term_frequency)) +
  geom_line(linewidth=1.1, alpha=0.8) +
  scale_x_log10() +
  scale_y_log10() +
  labs(x="Rank", y="Term Frequency")
freq_by_rank
lm(log10(term_frequency) ~ log10(rank), data = freq_by_rank)


# -----------RUN THE CODE FOR EACH WORD CLOUD SEPARATELY TO AVOID RUN-TIME ERROR------------
## Word Cloud (with names)----

# 1 Treasure Island
data_as_String <- paste(ti_book_clean$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# 2 Adventures of Huckleberry Finn
data_as_String <- paste(ahf_book_clean$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# 3 A Journey to the Centre of the Earth
data_as_String <- paste(jce_book_clean$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# 4 The Jungle Book
data_as_String <- paste(j_book_clean$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# 5 King Solomon’s Mines
data_as_String <- paste(ksm_book_clean$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# Books 1 to 5
data_as_String <- paste(books_cleaned$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()


## Word Cloud (without names)----

## Treasure Island
# Silver, Black, Gray, Long, Hands -> character names
# silver -> metal
# black, gray -> colours
# long -> adjective
# hands -> body part

## The Jungle Book
# Grey -> character name
# grey -> colour

## King Solomon's Mines
# Good -> character name
# good -> adjective
# Miss -> title
# miss -> verb

## Adventures of Huckleberry Finn
# Miss -> title
# miss -> verb

# Function to extract words surrounding the target words
extract_word_context <- function(text, target, window = 4) {
  # Split the text into words
  words <- unlist(str_split(text, "\\s+"))
  # Find all positions of "good"
  positions <- which(tolower(words) == tolower(target))  # Match target word, case-insensitive
  # If no occurrences are found, return an empty character vector
  if (length(positions) == 0) return(character(0))
  # Extract contexts
  contexts <- lapply(positions, function(pos) {
    # Start of context
    start_pos <- max(1, pos - window)
    # End of context
    end_pos <- min(length(words), pos + window)
    # Extract the context around the word
    context <- paste(words[start_pos:end_pos], collapse = " ")
    return(context)
  })
  # Flatten the list of contexts
  return(unlist(contexts))
}

# Apply the extraction function to each row in the book

# For "silver" contexts
silver_contexts <- ti_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "silver"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(silver_contexts$contexts)

# For "black" contexts
black_contexts <- ti_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "black"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(black_contexts$contexts)

# For "gray" contexts
## Treasure Island
ti_gray_contexts <- ti_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "gray"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(ti_gray_contexts$contexts)
## Jungle Book
j_gray_contexts <- j_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "gray"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(j_gray_contexts$contexts)

# For "greys" contexts
greys_contexts <- ksm_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "greys"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(greys_contexts$contexts)

# For "good" contexts
good_contexts <- ksm_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "good"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(good_contexts$contexts)

# For "miss" contexts
## Adventures of Huckleberry Finn
miss_contexts <- ahf_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "miss"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(miss_contexts$contexts)
## King Solomon's Mines
miss_contexts <- ksm_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "miss"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(miss_contexts$contexts)

# For "long" contexts
long_contexts <- ti_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "long"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(long_contexts$contexts)

# For "hands" contexts
hands_contexts <- ti_book %>%
  rowwise() %>%
  mutate(contexts = list(extract_word_context(text, target = "hands"))) %>%
  unnest(contexts) %>%
  filter(!is.na(contexts) & contexts != "")
# View the result
head(hands_contexts$contexts)


new_clean_book <- function(book, title) {
  replacements <- c(
    "\\bi'm\\b" = "i am", 
    "\\byou're\\b" = "you are", 
    "\\bhe's\\b"   = "he is",
    "\\bshe's\\b"   = "she is",
    "\\bit's\\b"   = "it is",
    "\\bwe're\\b"   = "we are",
    "\\bthey're\\b"   = "they are",
    "\\bi've\\b" = "i have",
    "\\byou've\\b" = "you have",
    "\\bwe've\\b" = "we have",
    "\\bthey've\\b" = "they have",
    "\\bi'd\\b" = "i would", 
    "\\bwasn't\\b" = "was not",
    "\\bhadn't\\b" = "had not",
    "\\bhaven't\\b" = "have not",
    "\\bwouldn't\\b" = "would not", 
    "\\bdoesn't\\b" = "does not", 
    "\\bcan't\\b" = "can not",
    "\\bshouldn't\\b" = "should not",
    "\\blet's\\b" = "let us",
    "\\bthere's\\b" = "there is",
    "\\bwhat's\\b" = "what is", 
    "\\bhow's\\b" = "how is", 
    "\\bwarn't\\b" = "it was not", 
    "\\byou'd\\b" = "you would", 
    "\\bhe'd\\b"   = "he would", 
    "\\bshe'd\\b" = "she would",
    "\\bwe'd\\b"   = "we would", 
    "\\bthey'd\\b"   = "they would", 
    "\\bi'll\\b" = "i will", 
    "\\byou'll\\b" = "you will", 
    "\\bhe'll\\b" = "he will", 
    "\\bshe'll\\b" = "she will", 
    "\\bwe'll\\b" = "we will", 
    "\\bthey'll\\b" = "they will", 
    "\\bisn't\\b" = "is not", 
    "\\bweren't\\b" = "were not", 
    "\\bhasn't\\b" = "has not",
    "\\bwon't\\b" = "will not",
    "\\bdon't\\b" = "do not",
    "\\bdidn't\\b" = "did not", 
    "\\bcouldn't\\b" = "could not",
    "\\bmustn't\\b" = "must not",
    "\\bthat's\\b" = "that is",
    "\\bwho's\\b" = "who is",
    "\\bwhere's\\b" = "where is",
    "\\baren't\\b" = "are not",
    "\\b'em\\b" = "them", 
    "\\bem\\b" = "them",
    "\\bain't\\b" = "am not", 
    "\\bdat\\b" = "that", 
    "\\bax\\b" = "ask",
    "\\bde\\b" = "the", 
    "\\bthy\\b" = "you", 
    "\\bthou\\b" = "your", 
    "\\bye\\b" = "you",
    "\\bper'aps\\b" = "perhaps",
    "\\ben\\b" = "and",
    "\\bole\\b" = "old",
    "\\ban\\b" = "and",
    "\\bdat\\b" = "that",
    "\\bdem\\b" = "them",
    "\\bdese\\b" = "these",
    "\\bdose\\b" = "those",
    "\\bdis\\b" = "this",
    "\\bdidnt\\b" = "did not",
    "\\bdont\\b" = "do not",
    "\\b'cause\\b" = "because",
    "\\byer\\b" = "your",
    "\\byou's\\b" = "you are",
    "\\bmo'\\b" = "more",
    "\\bwuz\\b" = "was",
    "\\bsez\\b" = "says",
    "\\bgimme\\b" = "give me",
    "\\blemme\\b" = "let me",
    "\\bgwyne\\b" = "going to",
    "\\bkase\\b" = "because",
    "\\bmars\\b" = "master",
    "\\bmisto\\b" = "mister",
    "\\bsho'\\b" = "sure",
    "\\bspec\\b" = "expect",
    "\\b'm\\b" = "am",
    "\\b'bout\\b" = "about",
    "\\bbout\\b" = "about",
    "\\bdey\\b" = "they",
    "\\bsich\\b" = "such",
    "\\btaint\\b" = "it is not",
    "\\btain't\\b" = "it is not",
    "\\btwas\\b" = "it was",
    "\\btwarnt\\b" = "it was not",
    "\\byo'\\b" = "your",
    "\\b'lowed\\b" = "allowed",
    "\\bcap'n\\b" = "captain"
  )
  book %>%
    mutate(text = str_remove_all(text, "\\b(Silver|SILVER|GOOD|Good|GRAY|Gray|Black|BLACK|Greys|GREYS|MISS|Miss|LONG|Long|HANDS|Hands)\\b")) %>%
    # Lowercasing
    mutate(text = str_to_lower(text)) %>%
    # Replace curly quotes and accent marks
    mutate(text = str_replace_all(text, "[‘’´`]", "'")) %>%
    # Replace dash-like punctuation with spaces (e.g. "mowgli--for" → "mowgli for")
    mutate(text = str_replace_all(text, "[-–—]+", " ")) %>%
    # Remove contractions
    mutate(text = reduce(names(replacements),
                         .init = text, 
                         ~ str_replace_all(.x, .y, replacements[[.y]]))) %>% 
    # Fix possessives like "mowgli's" → "mowgli"
    mutate(text = str_replace_all(text, "\\b(\\w+)'s\\b", "\\1"))  %>%
    # Remove special characters and numbers
    mutate(text = str_replace_all(text, "[^a-z\\s]", "")) %>%
    # Remove Roman numerals
    mutate(text = str_remove_all(text, "\\b(?i)(?=[mdclxvi])m{0,4}(cm|cd|d?c{0,3})(xc|xl|l?x{0,3})(ix|iv|v?i{0,3})\\b")) %>%
    unnest_tokens(word, text) %>%
    # Lemmatization
    mutate(word = lemmatize_words(word)) %>%
    anti_join(stop_words, by = "word") %>%
    # Remove common non-informative words
    filter(!word %in% c("said", "chapter", "illustration", "oclock", "ah", "ye", "illustrate", "ha")) %>% 
    mutate(book = title)
}


ti_clean_new <- new_clean_book(ti_book, "Treasure Island")
ahf_clean_new <- new_clean_book(ahf_book, "Adventures of Huckleberry Finn")
jce_clean_new <- new_clean_book(jce_book, "A Journey to the Centre of the Earth")
j_clean_new <- new_clean_book(j_book, "The Jungle Book")
ksm_clean_new <- new_clean_book(ksm_book, "King Solomon’s Mines")


# Removing names
ti_chars <- c("jim", "hawkins", "long", "john", "smollett", "trelawney", "livesey", "gunn", "ben", "pew", "blackdog", "israel",
              "hands", "flint", "arrow", "merry", "hunter", "joyce", "redruth", "captain", "pirate", "cook", "boatswain", 
              "dog", "billy", "bones", "tom") #silver, black, gray, long, hands

ahf_chars <- c("huck", "finn", "jim", "pap", "wilks", "duke", "king", "sally", "silas", "phelps", "tom", "sawyer", "judith", 
               "loftus", "boggs", "sherburn", "mary", "jane", "susan", "joanna", "grangerford", "shepherdson", "buck", "miss",
               "watson", "widow", "douglas", "sophia", "emmeline", "sherburn", "nigger") # miss

jce_chars <- c("professor", "lidenbrock", "otto", "axel", "grauben", "hans", "bjelke", "martha", "saknussemm", "arne", 
               "scientist", "icelandic", "guide", "monster", "reykjavik", "prehistoric", "uncle", "harry", "hardwigg")

j_chars <- c("smollett", "khan", "shere", "rikkitikkitavi", "rikkitikki", "rikkitikkis", "rikki", "tikki", "tavi", "kaa", "kaas", "mowgli", 
             "bagheera", "akela", "wolf", "baloo", "elephant", "toomai", "cub", "nag", "bull", "seal","snake", "sahib", 
             "kotick", "nagaina", "father", "mother", "child", "buffalo", "tiger", "camel", "bandarlog", "kala", "monkey", 
             "beast", "raksha", "chil", "hathi", "tabaqui", "mowglis", "greybrother", "brother", "messua", "buldeo", "mor",
             "ikky", "whitehood", "peter", "purna", "policeman", "petersen") #gray

ksm_chars <- c("allen", "quatermain", "sir", "henry", "curtis", "captain", "umbopa", "ignosi", "twala", "gagool", "infadoos", 
               "scragga", "fulata", "foulata", "brayley", "george", "neil", "ha", "silvestra", "veneer", "hunter", "soldier", 
               "ventvogel", "alphonse", "king", "solomon", "elephant", "ox") #good, greys, miss


ti_book_no_names <- ti_clean_new %>% filter(!word %in% ti_chars)
ahf_book_no_names <- ahf_clean_new %>% filter(!word %in% ahf_chars)
jce_book_no_names <- jce_clean_new %>% filter(!word %in% jce_chars)
j_book_no_names <- j_clean_new %>% filter(!word %in% j_chars)
ksm_book_no_names <- ksm_clean_new %>% filter(!word %in% ksm_chars)

# 1 Treasure Island
data_as_String <- paste(ti_book_no_names$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# 2 Adventures of Huckleberry Finn
data_as_String <- paste(ahf_book_no_names$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# 3 A Journey to the Centre of the Earth
data_as_String <- paste(jce_book_no_names$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# 4 The Jungle Book
data_as_String <- paste(j_book_no_names$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

# 5 King Solomon’s Mines
data_as_String <- paste(ksm_book_no_names$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()

books_no_names <- list(
  ti_book_no_names,
  ahf_book_no_names,
  jce_book_no_names,
  j_book_no_names,
  ksm_book_no_names
) %>% bind_rows()

# Books 1 to 5
data_as_String <- paste(books_no_names$word, collapse = " ")
clean_text <- str_replace_all(data_as_String, pattern = '[[:punct:]]+', replacement = '')
clean_text <- str_replace_all(clean_text, pattern = '[[:digit:]]+', replacement = '')
clean_text <- tolower(clean_text)
clean_text_df <- tibble(Text = clean_text)
tidy_text <- clean_text_df %>%
  unnest_tokens(word, Text) %>%
  anti_join(stop_words) %>%
  count(word, sort = TRUE)
set.seed(1234)
ggplot(head(tidy_text, 100), aes(label=word, size=n)) +
  geom_text_wordcloud() +
  scale_size_area(max_size=10) +
  theme_minimal()


## Sentiment Analysis ----

# 1. Load tidytext lexicons
bing_lex <- get_sentiments("bing") %>% distinct(word)
afinn_lex <- get_sentiments("afinn") %>% distinct(word)
nrc_lex <- get_sentiments("nrc") %>% distinct(word)

# 2. Load syuzhet lexicons
data("hash_sentiment_sentiword")
sentiword_lex <- as_tibble(hash_sentiment_sentiword) %>%
  rename(word = x, value = y) %>%
  distinct(word)

data("hash_sentiment_senticnet")
sentic_lex <- as_tibble(hash_sentiment_senticnet) %>%
  rename(word = x, value = y) %>%
  distinct(word)

# 3. Load VADER lexicon from GitHub
vader_lexicon_url <- "https://raw.githubusercontent.com/cjhutto/vaderSentiment/master/vaderSentiment/vader_lexicon.txt"
vader_lex <- read.delim(vader_lexicon_url, header = FALSE, sep = "\t",
                        col.names = c("word", "sentiment", "unused1", "unused2")) %>%
  select(word) %>%
  distinct()

# 4. Tokenise all books
ti_words <- ti_book_no_names %>% mutate(word = lemmatize_words(word)) %>% distinct(word)
ahf_words <- ahf_book_no_names %>% mutate(word = lemmatize_words(word)) %>% distinct(word)
jce_words <- jce_book_no_names %>% mutate(word = lemmatize_words(word)) %>% distinct(word)
j_words <- j_book_no_names %>% mutate(word = lemmatize_words(word)) %>% distinct(word)
ksm_words <- ksm_book_no_names %>% mutate(word = lemmatize_words(word)) %>% distinct(word)

# 5. Define similarity (Jaccard Index) function
calculate_similarity <- function(book_words_df, lexicon_df) {
  book_words <- pull(book_words_df, word)
  print(head(book_words))
  lexicon_words <- pull(lexicon_df, word)
  print(head(lexicon_words))
  common <- intersect(book_words, lexicon_words)
  print(head(common))
  print(length(common))
  print(length(book_words))
  # union_ <- union(book_words, lexicon_words)
  return(length(common) / length(book_words) * 100)  # Percentage
}

# 6. Store books and run comparisons
books <- list(
  "Treasure Island" = ti_words,
  "Adventures of Huckleberry Finn" = ahf_words,
  "A Journey to the Centre of the Earth" = jce_words,
  "The Jungle Book" = j_words,
  "King Solomon's Mines" = ksm_words
)

lexicons <- list(
  "Bing" = bing_lex,
  "AFINN" = afinn_lex,
  "NRC" = nrc_lex,
  "SentiWordNet" = sentiword_lex,
  "SenticNet" = sentic_lex,
  "VADER" = vader_lex
)

similarity_results <- map_dfr(names(books), function(book_name) {
  book_df <- books[[book_name]]
  
  map_dfr(names(lexicons), function(lex_name) {
    lex_df <- lexicons[[lex_name]]
    
    tibble(
      Book = book_name,
      Lexicon = lex_name,
      Similarity_Percentage = calculate_similarity(book_df, lex_df)
    )
  })
})

# 8. Output
print(similarity_results)

# Plot
ggplot(similarity_results, aes(x = Book, y = Similarity_Percentage, fill = Lexicon)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_brewer(palette = "Paired") +  # Try "Set2", "Paired", "Dark2", etc.
  labs(
    title = "Lexicon Coverage Similarity per Book",
    x = NULL,
    y = "Similarity (%)",
    fill = "Lexicon"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    legend.position = "bottom"
  )

################### SenticNET has the highest similarity score ###################

sentic_lex <- as_tibble(hash_sentiment_senticnet) %>%
  rename(word = x, value = y) %>%
  mutate(sentiment = case_when(
    value > 0 ~ "positive",
    value < 0 ~ "negative",
    TRUE ~ "neutral"
  )) %>%
  filter(sentiment %in% c("positive", "negative", "neutral")) %>% # neutral?
  select(word, sentiment) %>%
  distinct()

analyse_sentiment <- function(book_data, title) {
  sentiment_counts <- book_data %>%
    inner_join(sentic_lex, by = "word", relationship = "many-to-many") %>%
    group_by(sentiment) %>%
    summarise(count = n()) %>%
    arrange(desc(count)) %>%
    mutate(book = title)
  
  sentiment_final <- sentiment_counts %>%
    tidyr::spread(sentiment, count, fill = 0) %>%
    mutate(
      final_sentiment = case_when(
        positive > negative ~ "Positive",
        negative > positive ~ "Negative",
        TRUE ~ "Neutral"
      )
    )
  
  return(sentiment_final)
}

# Apply the function to both books

# For Treasure Island
ti_sentiment_result <- analyse_sentiment(ti_book_clean, "Treasure Island")
print(ti_sentiment_result)

# For Adventures of Huckleberry Finn
ahf_sentiment_result <- analyse_sentiment(ahf_book_clean, "Adventures of Huckleberry Finn")
print(ahf_sentiment_result)

# For JCE
jce_sentiment_result <- analyse_sentiment(jce_book_clean, "A Journey to the Centre of the Earth")
print(jce_sentiment_result)

# For J
j_sentiment_result <- analyse_sentiment(j_book_clean, "The Jungle Book")
print(j_sentiment_result)

# For KSM
ksm_sentiment_result <- analyse_sentiment(ksm_book_clean, "King Solomon's Mines")
print(ksm_sentiment_result)

# For combined
bookcl_sentiment_result <- analyse_sentiment(books_cleaned, "All five books")
print(bookcl_sentiment_result)

# Combine the results of both books
combined_sentiment_result <- bind_rows(ti_sentiment_result, ahf_sentiment_result, jce_sentiment_result, j_sentiment_result,
                                       ksm_sentiment_result, bookcl_sentiment_result)

combined_sentiment_result


#NO NAMES
# For Treasure Island
ti_sentiment_result <- analyse_sentiment(ti_book_no_names, "Treasure Island")
print(ti_sentiment_result)

# For Adventures of Huckleberry Finn
ahf_sentiment_result <- analyse_sentiment(ahf_book_no_names, "Adventures of Huckleberry Finn")
print(ahf_sentiment_result)

# For JCE
jce_sentiment_result <- analyse_sentiment(jce_book_no_names, "A Journey to the Centre of the Earth")
print(jce_sentiment_result)

# For J
j_sentiment_result <- analyse_sentiment(j_book_no_names, "The Jungle Book")
print(j_sentiment_result)

# For KSM
ksm_sentiment_result <- analyse_sentiment(ksm_book_no_names, "King Solomon's Mines")
print(ksm_sentiment_result)

# For combined
bookcl_sentiment_result <- analyse_sentiment(books_no_names, "All five books")
print(bookcl_sentiment_result)

# Combine the results of both books
combined_sentiment_result <- bind_rows(ti_sentiment_result, ahf_sentiment_result, jce_sentiment_result, j_sentiment_result,
                                       ksm_sentiment_result, bookcl_sentiment_result)

combined_sentiment_result



## Sentiment Arc Chapter-wise ----

# ---- Generic function to split books by chapter ----
split_chapters <- function(book_df, chapter_pattern) {
  book_df %>%
    mutate(chapter = cumsum(str_detect(text, regex(chapter_pattern, ignore_case = TRUE)))) %>%
    filter(chapter > 0)
}

# ---- Specialised split for Jungle Book (custom titles) ----
split_jungle_chapters <- function(book_df, titles) {
  book_df %>%
    mutate(text = str_trim(text)) %>%
    mutate(chapter = cumsum(text %in% titles)) %>%
    filter(chapter > 0)
}

# ---- Sentiment by chapter ----
get_sentiment_arc <- function(book_df, sentic_lex, title) {
  book_df %>%
    inner_join(sentic_lex, by = "word") %>%
    group_by(chapter) %>%
    summarise(sentiment_score = mean(ifelse(sentiment == "positive", 1, -1)),
              .groups = "drop") %>%
    mutate(book = title)
}


# ---- Plotting function ----
plot_sentiment_arc <- function(sentiment_data, title) {
  ggplot(sentiment_data, aes(x = chapter, y = sentiment_score)) +
    geom_line(color = "steelblue") +
    geom_smooth(method = "loess", se = FALSE, color = "red", linetype = "dashed") +
    #scale_fill_brewer(palette = "Paired") +
    labs(title = paste("Sentiment Arc -", title),
         x = "Chapter", y = "Average Sentiment Score") +
    theme_minimal()
}


# ---- Apply to each book ----

# Pattern-based chapter splits
ti_chap <- split_chapters(ti_book, "^chapter\\s+[ivxlc0-9]+")
ahf_chap <- split_chapters(ahf_book, "^chapter\\s+[ivxlc0-9]+\\.?")
ksm_chap <- split_chapters(ksm_book, "^chapter\\s+[ivxlc0-9]+\\.?")
jce_chap <- split_chapters(jce_book, "^chapter\\s+[0-9]+")

# Jungle Book titles (manually defined)
jb_titles <- c(
  "MOWGLI’S BROTHERS", "HUNTING-SONG OF THE SEEONEE PACK", "KAA’S HUNTING", "ROAD-SONG OF THE BANDAR-LOG",
  "\"TIGER! TIGER!\"", "MOWGLI’S SONG", "THE WHITE SEAL", "LUKANNON", "\"RIKKI-TIKKI-TAVI\"",
  "DARZEE’S CHAUNT", "TOOMAI OF THE ELEPHANTS", "SHIV AND THE GRASSHOPPER", "HER MAJESTY’S SERVANTS", 
  "PARADE-SONG OF THE CAMP ANIMALS")
j_chap <- split_jungle_chapters(j_book, jb_titles)
j_chap
j_book %>% filter(str_detect(text, "^\\s*[A-Z][A-Z\\s']{3,}$")) %>% print(n = 50) #Checking titles

# Normalize both text and titles
normalize_quotes <- function(x) {
  x %>%
    str_replace_all("[‘’´`]", "'") %>% 
    str_trim()}

# Apply normalization
jb_titles <- jb_titles %>% normalize_quotes()
j_chap <- j_book %>%
  mutate(text = normalize_quotes(text)) %>%
  mutate(chapter = cumsum(text %in% jb_titles)) %>%
  filter(chapter > 0)

# Create cleaned + chaptered datasets
ti_chap_clean <- clean_book(ti_chap, "Treasure Island")
ahf_chap_clean <- clean_book(ahf_chap, "Adventures of Huckleberry Finn")
jce_chap_clean <- clean_book(jce_chap, "A Journey to the Centre of the Earth")
ksm_chap_clean <- clean_book(ksm_chap, "King Solomon’s Mines")
j_chap_clean <- clean_book(j_chap, "The Jungle Book")

# Without names
ti_chap_no_names <- new_clean_book(ti_chap, "Treasure Island") %>% filter(!word %in% ti_chars)
ahf_chap_no_names <- new_clean_book(ahf_chap, "Adventures of Huckleberry Finn") %>% filter(!word %in% ahf_chars)
jce_chap_no_names <- new_clean_book(jce_chap, "A Journey to the Centre of the Earth") %>% filter(!word %in% jce_chars)
ksm_chap_no_names <- new_clean_book(ksm_chap, "King Solomon’s Mines") %>% filter(!word %in% ksm_chars)
j_chap_no_names <- new_clean_book(j_chap, "The Jungle Book") %>% filter(!word %in% j_chars)

# Sentiment arcs (with and without names)
ti_arc <- get_sentiment_arc(ti_chap_clean, sentic_lex, "Treasure Island (With Names)")
ti_arc_no <- get_sentiment_arc(ti_chap_no_names, sentic_lex, "Treasure Island (No Names)")

ahf_arc <- get_sentiment_arc(ahf_chap_clean, sentic_lex, "Huckleberry Finn (With Names)")
ahf_arc_no <- get_sentiment_arc(ahf_chap_no_names, sentic_lex, "Huckleberry Finn (No Names)")

jce_arc <- get_sentiment_arc(jce_chap_clean, sentic_lex, "Centre of the Earth (With Names)")
jce_arc_no <- get_sentiment_arc(jce_chap_no_names, sentic_lex, "Centre of the Earth (No Names)")

ksm_arc <- get_sentiment_arc(ksm_chap_clean, sentic_lex, "King Solomon’s Mines (With Names)")
ksm_arc_no <- get_sentiment_arc(ksm_chap_no_names, sentic_lex, "King Solomon’s Mines (No Names)")

j_arc <- get_sentiment_arc(j_chap_clean, sentic_lex, "Jungle Book (With Names)")
j_arc_no <- get_sentiment_arc(j_chap_no_names, sentic_lex, "Jungle Book (No Names)")

# ---- Plotting ----
plot_sentiment_arc(ti_arc, "Treasure Island (With Names)")
plot_sentiment_arc(ti_arc_no, "Treasure Island (No Names)")

plot_sentiment_arc(ahf_arc, "Adventures of Huckleberry Finn (With Names)")
plot_sentiment_arc(ahf_arc_no, "Adventures of Huckleberry Finn (No Names)")

plot_sentiment_arc(jce_arc, "A Journey to the Centre of the Earth (With Names)")
plot_sentiment_arc(jce_arc_no, "A Journey to the Centre of the Earth (No Names)")

plot_sentiment_arc(j_arc, "The Jungle Book (With Names)")
plot_sentiment_arc(j_arc_no, "The Jungle Book (No Names)")

plot_sentiment_arc(ksm_arc, "King Solomon's Mines (With Names)")
plot_sentiment_arc(ksm_arc_no, "King Solomon's Mines (No Names)")



## BERT Analysis ----

# Use the environment
use_condaenv("r-bert", required = TRUE)

# Use transformers via reticulate
transformers <- import("transformers")
bert_pipeline <- transformers$pipeline("sentiment-analysis")

# Function: Split text into chunks below 512 tokens
split_text_into_chunks <- function(text, max_words = 100) {
  words <- unlist(str_split(text, "\\s+"))
  chunks <- split(words, ceiling(seq_along(words) / max_words))
  chunks_text <- sapply(chunks, paste, collapse = " ")
  return(chunks_text)
}

# Combine all words in each book into one text, then split
ti_full_text <- ti_book_clean %>%
  arrange(row_number()) %>%
  pull(word) %>%
  paste(collapse = " ")
ahf_full_text <- ahf_book_clean %>%
  arrange(row_number()) %>%
  pull(word) %>%
  paste(collapse = " ")
jce_full_text <- jce_book_clean %>%
  arrange(row_number()) %>%
  pull(word) %>%
  paste(collapse = " ")
j_full_text <- j_book_clean %>%
  arrange(row_number()) %>%
  pull(word) %>%
  paste(collapse = " ")
ksm_full_text <- ksm_book_clean %>%
  arrange(row_number()) %>%
  pull(word) %>%
  paste(collapse = " ")

ti_chunks <- split_text_into_chunks(ti_full_text, max_words = 100)
ahf_chunks <- split_text_into_chunks(ahf_full_text, max_words = 50)
jce_chunks <- split_text_into_chunks(jce_full_text, max_words = 100)
j_chunks <- split_text_into_chunks(j_full_text, max_words = 100)
ksm_chunks <- split_text_into_chunks(ksm_full_text, max_words = 100)

# Run BERT sentiment on each chunk
ti_bert_results <- lapply(ti_chunks, function(chunk) {
  result <- bert_pipeline(chunk)[[1]]
  list(label = result$label, score = result$score)
})
ahf_bert_results <- lapply(ahf_chunks, function(chunk) {
  result <- bert_pipeline(chunk)[[1]]
  list(label = result$label, score = result$score)
})
jce_bert_results <- lapply(jce_chunks, function(chunk) {
  result <- bert_pipeline(chunk)[[1]]
  list(label = result$label, score = result$score)
})
j_bert_results <- lapply(j_chunks, function(chunk) {
  result <- bert_pipeline(chunk)[[1]]
  list(label = result$label, score = result$score)
})
ksm_bert_results <- lapply(ksm_chunks, function(chunk) {
  result <- bert_pipeline(chunk)[[1]]
  list(label = result$label, score = result$score)
})


# Convert to a tibble
ti_bert_df <- bind_rows(ti_bert_results) %>%
  group_by(label) %>%
  summarise(avg_score = mean(score), count = n(), .groups = "drop") %>%
  mutate(book = "Treasure Island")

ahf_bert_df <- bind_rows(ahf_bert_results) %>%
  group_by(label) %>%
  summarise(avg_score = mean(score), count = n(), .groups = "drop") %>%
  mutate(book = "Adventures of Huckleberry Finn")

jce_bert_df <- bind_rows(jce_bert_results) %>%
  group_by(label) %>%
  summarise(avg_score = mean(score), count = n(), .groups = "drop") %>%
  mutate(book = "A Journey to the Centre of the Earth")

j_bert_df <- bind_rows(j_bert_results) %>%
  group_by(label) %>%
  summarise(avg_score = mean(score), count = n(), .groups = "drop") %>%
  mutate(book = "The Jungle Book")

ksm_bert_df <- bind_rows(ksm_bert_results) %>%
  group_by(label) %>%
  summarise(avg_score = mean(score), count = n(), .groups = "drop") %>%
  mutate(book = "King Solomon's Mines")

ti_bert_df
ahf_bert_df
jce_bert_df
j_bert_df
ksm_bert_df

# Use your conda/python environment with transformers installed
use_condaenv("r-bert", required = TRUE)

# Import transformers from Python
transformers <- import("transformers")
bert_pipeline <- transformers$pipeline("sentiment-analysis")

# Function to clean text for BERT input
clean_for_bert <- function(book_df) {
  book_df %>%
    # Remove empty lines, Gutenberg headers, illustrations, chapter headings
    filter(!str_detect(text, regex("^\\s*$|\\[illustration\\]|^chapter|project gutenberg", ignore_case = TRUE))) %>%
    mutate(text = str_trim(text)) %>%
    mutate(text = str_replace_all(text, "[‘’“”]", "'")) %>%
    mutate(text = str_replace_all(text, "[–—]", "-")) %>%
    # Remove lines with only digits or roman numerals
    filter(!str_detect(text, "^\\d+$")) %>%
    filter(!str_detect(text, regex("\\b[mdclxvi]+\\b", ignore_case = TRUE))) %>%
    # Combine all lines into one big string
    summarise(full_text = paste(text, collapse = " ")) %>%
    pull(full_text)
}

# Function to split text into chunks (~100 words)
split_text_into_chunks <- function(text, max_words = 100) {
  words <- unlist(str_split(text, "\\s+"))
  chunks <- split(words, ceiling(seq_along(words) / max_words))
  sapply(chunks, paste, collapse = " ")
}

# Clean each book for BERT
ti_text <- clean_for_bert(ti_book)
ahf_text <- clean_for_bert(ahf_book)
jce_text <- clean_for_bert(jce_book)
j_text <- clean_for_bert(j_book)
ksm_text <- clean_for_bert(ksm_book)

# Split into chunks (max 100 words to stay safe under 512 tokens)
ti_chunks <- split_text_into_chunks(ti_text)
ahf_chunks <- split_text_into_chunks(ahf_text)
jce_chunks <- split_text_into_chunks(jce_text)
j_chunks <- split_text_into_chunks(j_text)
ksm_chunks <- split_text_into_chunks(ksm_text)

run_bert_analysis <- function(chunks, book_name) {
  results <- lapply(chunks, function(chunk) {
    res <- bert_pipeline(chunk)[[1]]
    list(label = res$label, score = res$score)
  })
  
  df <- bind_rows(results) %>%
    mutate(sentiment_value = if_else(label == "POSITIVE", 1, -1),
           weighted_score = sentiment_value * score,
           book = book_name)
  
  # Compute average weighted sentiment score
  summary_df <- df %>%
    summarise(overall_sentiment_score = mean(weighted_score)) %>%
    mutate(book = book_name)
  
  return(summary_df)
}

# Run for each book
ti_bert_df <- run_bert_analysis(ti_chunks, "Treasure Island")
ahf_bert_df <- run_bert_analysis(ahf_chunks, "Adventures of Huckleberry Finn")
jce_bert_df <- run_bert_analysis(jce_chunks, "A Journey to the Centre of the Earth")
j_bert_df <- run_bert_analysis(j_chunks, "The Jungle Book")
ksm_bert_df <- run_bert_analysis(ksm_chunks, "King Solomon's Mines")

# Combine all results
all_bert_results <- bind_rows(ti_bert_df, ahf_bert_df, jce_bert_df, j_bert_df, ksm_bert_df)

print(all_bert_results)


## Feedback System for Authors ----

get_sentiment_labels <- function(text_chunks, pipeline) {
  results <- lapply(text_chunks, function(chunk) {
    tryCatch({
      res <- pipeline(chunk)
      list(label = res[[1]]$label, score = res[[1]]$score)
    }, error = function(e) list(label = NA, score = NA))
  })
  do.call(rbind, lapply(results, as.data.frame))
}

ti_text <- ti_book_clean %>% pull(word) %>% paste(collapse = " ")
ti_chunks <- split_text_into_chunks(ti_text, max_words = 100)
ti_sentiments <- get_sentiment_labels(ti_chunks, bert_pipeline)

ti_sentiments <- ti_sentiments %>%
  mutate(chunk_id = row_number()) %>%
  mutate(label = tolower(label))  # 'POSITIVE' to 'positive'

generate_feedback <- function(sentiments_df, title) {
  sentiment_trend <- sentiments_df %>%
    count(label) %>%
    mutate(percent = n / sum(n) * 100)
  
  summary <- paste0("Feedback for \"", title, "\":\n\n")
  
  if (any(is.na(sentiments_df$label))) {
    summary <- paste0(summary, "- Some chunks could not be analyzed. Consider simplifying complex language.\n")
  }
  
  if ("positive" %in% sentiment_trend$label && sentiment_trend$percent[sentiment_trend$label == "positive"] > 70) {
    summary <- paste0(summary, "- The text is heavily positive. Consider introducing conflict or emotional tension.\n")
  }
  
  if ("negative" %in% sentiment_trend$label && sentiment_trend$percent[sentiment_trend$label == "negative"] > 70) {
    summary <- paste0(summary, "- The text is very negative. Balancing tone could help engage readers.\n")
  }
  
  if (nrow(sentiment_trend) == 1) {
    summary <- paste0(summary, "- The emotional tone is flat throughout. Consider adding ups and downs to engage readers emotionally.\n")
  }
  
  sentiment_changes <- sum(diff(as.numeric(factor(sentiments_df$label))) != 0, na.rm = TRUE)
  
  if (sentiment_changes < length(sentiments_df$label) * 0.2) {
    summary <- paste0(summary, "- The emotional arc is quite static. Introduce more contrast between segments.\n")
  } else {
    summary <- paste0(summary, "- Good emotional variation detected. This keeps readers engaged.\n")
  }
  
  return(summary)
}

all_books <- list(
  "Treasure Island" = ti_book_clean,
  "Adventures of Huckleberry Finn" = ahf_book_clean,
  "Journey to the Centre of the Earth" = jce_book_clean,
  "The Jungle Book" = j_book_clean,
  "King Solomon's Mines" = ksm_book_clean
)

for (book_name in names(all_books)) {
  book_text <- all_books[[book_name]] %>% pull(word) %>% paste(collapse = " ")
  chunks <- split_text_into_chunks(book_text)
  sentiments <- get_sentiment_labels(chunks, bert_pipeline) %>%
    mutate(chunk_id = row_number()) %>% mutate(label = tolower(label))
  message(generate_feedback(sentiments, book_name))
}
