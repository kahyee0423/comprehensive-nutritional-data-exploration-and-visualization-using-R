# 2. You are given ten text files, 
#   Q2_Part_01.txt, Q2_Part_02.txt, Q2_Part_03.txt, Q2_Part_04.txt,
#   Q2_Part_05.txt, Q2_Part_06.txt, Q2_Part_07.txt, Q2_Part_08.txt, Q2_Part_09.txt, and Q2_Part_10.txt.
#   Each text file contains write-up related to a topic “analytics”.
#   Construct an R programme that reads in all the files. Count the total number for the following words:
#   “analytics”, “insight”, and “of”, that appear in all the ten files.
#   Extend your program with one additional feature of your own design. The extension must be developed using standard R libraries only, 
#   not AI tools or external APIs. Thoroughly describe the design with clear and detailed information in the report.

setwd("C:/Users/hp/Downloads/Q2")

part1 <- paste(readLines("Q2_Part_01.txt", warn = FALSE), collapse = " ")
part2 <- paste(readLines("Q2_Part_02.txt", warn = FALSE), collapse = " ")
part3 <- paste(readLines("Q2_Part_03.txt", warn = FALSE), collapse = " ")
part4 <- paste(readLines("Q2_Part_04.txt", warn = FALSE), collapse = " ")
part5 <- paste(readLines("Q2_Part_05.txt", warn = FALSE), collapse = " ")
part6 <- paste(readLines("Q2_Part_06.txt", warn = FALSE), collapse = " ")
part7 <- paste(readLines("Q2_Part_07.txt", warn = FALSE), collapse = " ")
part8 <- paste(readLines("Q2_Part_08.txt", warn = FALSE), collapse = " ")
part9 <- paste(readLines("Q2_Part_09.txt", warn = FALSE), collapse = " ")
part10 <- paste(readLines("Q2_Part_10.txt", warn = FALSE), collapse = " ")

files <- list(
  PART1 = part1,
  PART2 = part2,
  PART3 = part3,
  PART4 = part4,
  PART5 = part5,
  PART6 = part6,
  PART7 = part7,
  PART8 = part8,
  PART9 = part9,
  PART10 = part10
)

# Combine all the file texts into one large string for overall word counting
all_text <- paste(unlist(files), collapse = " ")

# Function to count occurrences of a word
count_word <- function(text, word) {
  sum(tolower(strsplit(text, "\\W+")[[1]]) == tolower(word))
}

# Count three target words
analytics_count <- count_word(all_text, "analytics")
insight_count <- count_word(all_text, "insight")
of_count <- count_word(all_text, "of")

cat("Word counts across all files:\n")
cat("analytics:", analytics_count, "\n")
cat("insight:", insight_count, "\n")
cat("of:", of_count, "\n")

# Additional features
sentences <- unlist(strsplit(all_text, "[.!?]"))
sentence_lengths <- lengths(strsplit(sentences, "\\W+"))

num_sentences <- length(sentences)
avg_sentence_length <- mean(sentence_lengths)

words <- tolower(unlist(strsplit(all_text, "\\W+")))
words <- words[words != ""]  

num_unique_words <- length(unique(words))

word_freq <- table(words)
word_freq_sorted <- sort(word_freq, decreasing = TRUE)
top_n <- 10
top_words <- head(word_freq_sorted, n = top_n)

# Output
cat("Number of sentences:", num_sentences, "\n")
cat("Average sentence length (words):", round(avg_sentence_length, 2), "\n")
cat("Number of unique words used:", num_unique_words, "\n")
cat("Top 10 words and their frequencies:\n")
print(top_words)