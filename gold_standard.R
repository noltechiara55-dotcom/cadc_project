library(tidyverse)
library(tidytext)
library(dplyr)
library(readr)

### PART 1
titles_cnn <- read_csv("cnn.csv")


### getting the tweets
set.seed(23)
sample_50 <- titles_cnn |>
  distinct(title, .keep_all = TRUE) |>
  slice_sample(n = 50) |>
  transmute(id = row_number(), title, original_id = id)

cat(paste0(1:50, ". ", sample_50$title), sep = "\n\n")

### distancing - 1; non-distancing - 0; otherwise, 99
coder_a <- c("1", "0", "99", "0", "0", "99", "99", "99", "99", "0",
             "1", "0", "99", "1", "99", "99", "0", "1", "99", "99",
             "99", "99", "0", "0", "99", "1", "99", "1", "1", "1",
             "99", "1", "99", "99", "99", "99", "99", "1", "1", "99",
             "99", "99", "1", "99", "99", "99", "99", "0", "99", "1")
coder_b <- c("1", "0", "99", "0", "99", "99", "99", "99", "99", "0",   
             "99", "0", "99", "1", "99", "99", "1", "0", "1", "99",   
             "99", "99", "0", "0", "99", "1", "99", "99", "99", "1", 
             "99", "0", "99", "99", "99", "99", "99", "0", "0", "99",  
             "99", "99", "1", "99", "99", "99", "99", "0", "99", "99")

coded <- sample_50 |>
  mutate(coder_a = coder_a,
         coder_b = coder_b)

coded |> count(coder_a)
coded |> count(coder_b)


### read disagreements
disagreements <- coded |>
  filter(coder_a != coder_b)
cat(paste0(disagreements$title,"(",disagreements$coder_a, " / ", disagreements$coder_b, "): "), sep = "\n\n")


### PART 2
titles_fox<- read_csv("foxnews.csv")

### getting the tweets
set.seed(23)
sample2_50 <- titles_fox |>
  distinct(title, .keep_all = TRUE) |>
  slice_sample(n = 50) |>
  transmute(id = row_number(), title, original_id = id)

cat(paste0(1:50, ". ", sample2_50$title), sep = "\n\n")

### distancing - 1; non-distancing - 0; otherwise, 99
coder_A <- c("99", "1", "99", "0", "0", "99", "1", "99", "1", "99",
             "99", "0", "0", "1", "99", "1", "99", "1", "99", "99",
             "99", "99", "99", "99", "99", "0", "99", "99", "99", "99",
             "99", "1", "99", "99", "99", "1", "99", "99", "99", "99",
             "99", "99", "99", "99", "99", "99", "99", "99", "99", "1")
coder_B <- c("99", "1", "99", "0", "1", "99", "0", "99", "1", "99",   
             "99", "99", "1", "99", "99", "1", "99", "99", "99", "1",   
             "99", "99", "99", "99", "99", "99", "99", "99", "99", "99",   
             "99", "99", "99", "99", "99", "1", "99", "99", "99", "99",   
             "99", "99", "99", "99", "99", "99", "99", "99", "99", "99")


coded2 <- sample2_50 |>
  mutate(coder_A = coder_A,
         coder_B = coder_B)

coded2 |> count(coder_A)
coded2 |> count(coder_B)


### read disagreements
disagreements2 <- coded2 |>
  filter(coder_A != coder_B)

cat(paste0(disagreements2$title,"(",disagreements2$coder_A, " / ", disagreements2$coder_B, "): "), sep = "\n\n")



gold_cnn <- c(
  "1", "0", "99", "0", "0", "99", "99", "99", "99", "0",
  "99", "0", "99", "1", "99", "99", "1", "1", "99", "99",
  "99", "99", "0", "0", "99", "1", "99", "1", "1", "1",
  "99", "1", "99", "99", "99", "99", "99", "1", "1", "99",
  "99", "99", "1", "99", "99", "99", "99", "0", "99", "99"
)

coded_gold <- coded |>
  mutate(
    source = "cnn",
    agreed = if_else(coder_a == coder_b, coder_a, NA_character_),
    gold = gold_cnn
  ) |>
  select(source, id, title, coder_a, coder_b, gold)

gold_fox <- c(
  "99", "1", "99", "0", "0", "99", "1", "99", "1", "99",
  "99", "99", "0", "99", "99", "1", "99", "99", "99", "1",
  "99", "99", "99", "99", "99", "0", "99", "99", "99", "99",
  "99", "0", "99", "99", "99", "1", "99", "99", "99", "99",
  "99", "99", "99", "99", "99", "99", "99", "99", "99", "1"
)

coded2_gold <- coded2 |>
  rename(coder_a = coder_A, coder_b = coder_B) |>
  mutate(
    source = "foxnews",
    gold = gold_fox
  ) |>
  select(source, id, title, coder_a, coder_b, gold)

gold_standard <- bind_rows(coded_gold, coded2_gold) |>
  mutate(gold_id = row_number()) |>
  select(gold_id, source, source_id = id, title, coder_a, coder_b, gold)

gold_standard

p_o <- mean(gold_standard$coder_a == gold_standard$coder_b)
p_o

#0.79

labels <- c("0", "1", "99")
marg_a <- prop.table(table(factor(gold_standard$coder_a, levels = labels)))
marg_b <- prop.table(table(factor(gold_standard$coder_b, levels = labels)))

p_e <- sum(marg_a * marg_b)                    # agreement expected by chance
p_e
#agreement by chance Cohen's K = 0.5162

write_csv(gold_standard, "gold_standard.csv")
