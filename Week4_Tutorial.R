#IDDS 570 Text as Data Spring 2026
#Week 4 Tutorial
#Topic: Text Representation (1)

#packages
library(tibble)
library(dplyr)
library(readr)
library(ggplot2)
library(quanteda)
library(quanteda.textstats)

#load data
txt_circle    <- read_file("texts/A07594__Circle_of_Commerce.txt")
txt_free      <- read_file("texts/B14801__Free_Trade.txt")
txt_third     <- read_file("texts/A06785.txt")

#create one df
texts <- c(
  "Circle_of_Commerce" = txt_circle,
  "Free_Trade"         = txt_free,
  "Third_Text_A06785"  = txt_third
)

corp <- corpus(texts)

#tokenize and data cleaning

toks <- tokens(
    corp, 
    remove_punct = TRUE,
    remove_numbers = TRUE,
    remove_symbols = TRUE
)

toks <- tokens_tolower(toks)

custom_stop <- c(
    "vnto","haue","doo","hath","bee","ye","thee","hee","shall","hast","doe",
  "beene","thereof","thus" 
)

toks <- tokens_remove(toks, pattern=c(stopwords("en"), custom_stop))

#building a DFM using quanteda

dfm_mat <- dfm(toks)

dfm_mat

#inspecting top 25 features
topfeatures(dfm_mat, 25)
#we could use this to potentially remove some more stop words

#### COMPARING THE THREE TEXTS

#measuring the pairwise Pearson correlation between the vectors across all the word features

# correlation similarity
sim_cor <- textstat_simil(
    dfm_mat,
    method = "correlation",
    margin = "documents"
)
sim_cor

#measuring the cosine similarity between each document as represented by a vector
#cosine similarity measures the distance between them as vectors by measuring the angle between them

sim_cos <- textstat_simil(
    dfm_mat,
    method="cosine",
    margin="documents"
)
sim_cos

#Using TF-IDF

dfm_tfidf <- dfm_tfidf(dfm_mat) 

dfm_tfidf

topfeatures(dfm_tfidf, 20)

#if we want to use dfm_tfidf in base R we have to convert it from a quanteda object to a matrix
tfidf_mat <- as.matrix(dfm_tfidf)

#tfidf_mat is a matrix where the rows are documents, the columns are the terms in a corpus
#the values are the TF-IDF weights (instead of the raw counts)

#we can extract the words with the top TF-IDF values for each text

# Circle of Commerce
circle_tfidf <- tfidf_mat["Circle_of_Commerce", ]

# Sort and get top 20
top_circle <- sort(circle_tfidf, decreasing = TRUE)[1:20]
top_circle

# Free Trade
free_tfidf <- tfidf_mat["Free_Trade", ]

# Sort and get top 20
top_free <- sort(free_tfidf, decreasing = TRUE)[1:20]
top_free

# A06786
A06785_tfidf <- tfidf_mat["Third_Text_A06785", ]

# Sort and get top 20
top_A06785 <- sort(A06785_tfidf, decreasing = TRUE)[1:20]
top_A06785

#visualizing the most characteristic terms for each document

tfidf_top_tbl <- bind_rows(
  tibble(document = "Circle of Commerce", term = names(top_circle), tfidf = unname(top_circle)),
  tibble(document = "Free Trade",         term = names(top_free),   tfidf = unname(top_free)),
  tibble(document = "Third Text",         term = names(top_A06785),  tfidf = unname(top_A06785))
)

ggplot(tfidf_top_tbl, aes(x = tfidf, y = reorder(term, tfidf))) +
  geom_col() +
  facet_wrap(~ document, scales = "free_y") +
  labs(
    title = "Most Characteristic Terms by Document (TF–IDF)",
    x = "TF–IDF score",
    y = NULL
  ) +
  theme_minimal()
