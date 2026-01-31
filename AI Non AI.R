install.packages(c("dplyr", "tm", "stringr"))
install.packages("textclean")
install.packages("emoji")
install.packages("textstem")
install.packages("hunspell")
install.packages("tidytext")
install.packages("dplyr")
install.packages("tibble")
install.packages("text2vec")

library(dplyr)
library(tm)
library(stringr)

ai_papers <- read.csv("D:/Class Info/11th Semester/Data Science/Final Viva/AI_Papers.csv", stringsAsFactors = FALSE)

non_ai_papers <- read.csv("D:/Class Info/11th Semester/Data Science/Final Viva/Non-AI_Papers.csv", stringsAsFactors = FALSE)

head(ai_papers)
head(non_ai_papers)


ai_preprocessed <- ai_papers %>%
  mutate(Abstract = tolower(Abstract))

non_ai_preprocessed <- non_ai_papers %>%
  mutate(Abstract = tolower(Abstract))


ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = str_replace_all(Abstract, "[[:punct:]]", " "))

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = str_replace_all(Abstract, "[[:punct:]]", " "))


ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = str_replace_all(Abstract, "[0-9]", " "))

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = str_replace_all(Abstract, "[0-9]", " "))


ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = str_replace_all(Abstract, "[^a-z\\s]", " "))

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = str_replace_all(Abstract, "[^a-z\\s]", " "))


clean_html <- function(text) {
  
  text <- str_replace_all(text, "<[^>]*>", " ")
  text <- str_replace_all(text, "&amp;", "&")
  text <- str_replace_all(text, "&lt;", "<")
  text <- str_replace_all(text, "&gt;", ">")
  text <- str_replace_all(text, "&quot;", '"')
  text <- str_replace_all(text, "&apos;", "'")
  text <- str_replace_all(text, "&#\\d+;", " ")  
  text <- str_replace_all(text, "&[A-Za-z]+;", " ")  
  return(text)
}

ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = clean_html(Abstract))

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = clean_html(Abstract))


ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = str_trim(str_squish(Abstract)))

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = str_trim(str_squish(Abstract)))


stop_words <- stopwords("en")


remove_stopwords <- function(text) {
  words <- str_split(text, "\\s+")[[1]]
  
  cleaned_words <- words[!words %in% stop_words & words != ""]
  
  paste(cleaned_words, collapse = " ")
}


ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = sapply(Abstract, remove_stopwords))


non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = sapply(Abstract, remove_stopwords))


ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = str_split(Abstract, "\\s+")) %>%          
  mutate(Abstract = lapply(Abstract, function(x) x[x != ""]))  


non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = str_split(Abstract, "\\s+")) %>%
  mutate(Abstract = lapply(Abstract, function(x) x[x != ""]))


library(textstem)

lemmatize_tokens <- function(tokens) {
  lemmatize_words(tokens)
}

ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = lapply(Abstract, lemmatize_tokens))

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = lapply(Abstract, lemmatize_tokens))


library(textclean)
expand_contractions_in_tokens <- function(tokens) {
  text <- paste(tokens, collapse = " ")
  expanded_text <- replace_contraction(text)
  new_tokens <- str_split(expanded_text, "\\s+")[[1]]
  new_tokens <- new_tokens[new_tokens != "" & !is.na(new_tokens)]
  return(new_tokens)
}

ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = lapply(Abstract, expand_contractions_in_tokens))

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = lapply(Abstract, expand_contractions_in_tokens))


library(emoji)

replace_emojis_in_tokens <- function(tokens) {
  text <- paste(tokens, collapse = " ")
  text_with_desc <- replace_emoji(text)
  text_with_desc <- str_replace_all(text_with_desc, "_", " ")
  new_tokens <- str_split(text_with_desc, "\\s+")[[1]]
  new_tokens <- new_tokens[new_tokens != "" & !is.na(new_tokens)]
  return(new_tokens)
}

ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = lapply(Abstract, replace_emojis_in_tokens))

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = lapply(Abstract, replace_emojis_in_tokens))








if (!require("hunspell")) install.packages("hunspell")
library(hunspell)
library(dplyr)


build_correction_dict <- function(all_tokens_list) {
  
  unique_words <- unique(unlist(all_tokens_list))
  
  
  bad <- !hunspell_check(unique_words)
  misspelled <- unique_words[bad]
  
  
  suggestions <- hunspell_suggest(misspelled)
  
  
  correction_dict <- character()
  for (i in seq_along(misspelled)) {
    if (length(suggestions[[i]]) > 0) {
      correction_dict[misspelled[i]] <- suggestions[[i]][1]
    } else {
      correction_dict[misspelled[i]] <- misspelled[i] 
    }
  }
  return(correction_dict)
}


all_tokens <- c(ai_preprocessed$Abstract, non_ai_preprocessed$Abstract)


cat("Building correction dictionary from unique words...\n")
correction_dict <- build_correction_dict(all_tokens)
cat("Found", length(correction_dict), "words to correct.\n")


correct_tokens_fast <- function(tokens) {
  
  tokens[tokens %in% names(correction_dict)] <- 
    correction_dict[tokens[tokens %in% names(correction_dict)]]
  return(tokens)
}


cat("Applying corrections to AI papers...\n")
ai_preprocessed <- ai_preprocessed %>%
  mutate(Abstract = lapply(Abstract, correct_tokens_fast))

cat("Applying corrections to Non-AI papers...\n")
non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(Abstract = lapply(Abstract, correct_tokens_fast))

cat("Spelling correction completed\n")










library(dplyr)
library(tidytext)
library(tidyr)
library(Matrix)  


ai_preprocessed <- ai_preprocessed %>%
  mutate(class = "AI",
         Paper_ID = as.character(Paper_ID)) 

non_ai_preprocessed <- non_ai_preprocessed %>%
  mutate(class = "Non-AI",
         Paper_ID = as.character(Paper_ID))


full_data <- bind_rows(ai_preprocessed, non_ai_preprocessed) %>%
  select(Paper_ID, Title, Abstract, class)


tidy_tokens <- full_data %>%
  mutate(doc_id = row_number()) %>%
  unnest(tokens = Abstract) %>%
  select(doc_id, Paper_ID, class, token = tokens)


tfidf_data <- tidy_tokens %>%
  count(doc_id, token, name = "tf") %>%           
  bind_tf_idf(token, doc_id, tf) %>%             
  select(doc_id, token, tf_idf)


tfidf_matrix <- tfidf_data %>%
  cast_sparse(doc_id, token, tf_idf)


labels <- full_data %>%
  mutate(doc_id = row_number()) %>%
  select(doc_id, Paper_ID, Title, class)


tfidf_df_preview <- as.data.frame(as.matrix(tfidf_matrix[1:6, 1:10]))
print(tfidf_df_preview)


cat("TF-IDF matrix dimensions:", dim(tfidf_matrix), "\n")
cat("Number of documents:", nrow(full_data), "\n")
cat("Number of unique terms:", ncol(tfidf_matrix), "\n")
cat("Classes: AI =", sum(labels$class == "AI"), 
    ", Non-AI =", sum(labels$class == "Non-AI"), "\n") 
















library(dplyr)
library(tidytext)
library(Matrix)


tfidf_data <- tidy_tokens %>%
  count(doc_id, token, name = "tf") %>%
  bind_tf_idf(token, doc_id, tf)


tfidf_with_class <- tfidf_data %>%
  left_join(labels %>% select(doc_id, class), by = "doc_id")


contrast_scores <- tfidf_with_class %>%
  group_by(token, class) %>%
  summarise(mean_tfidf = mean(tf_idf), .groups = "drop") %>%
  pivot_wider(names_from = class, values_from = mean_tfidf, values_fill = 0) %>%
  rename(mean_tfidf_AI = `AI`, mean_tfidf_NonAI = `Non-AI`) %>%
  mutate(diff = abs(mean_tfidf_AI - mean_tfidf_NonAI)) %>%
  arrange(desc(diff))


n_features <- 3000  
contrastive_terms <- head(contrast_scores, n_features)$token

cat("Selected", length(contrastive_terms), "contrastive terms for feature selection.\n")


tfidf_contrastive <- tfidf_data %>%
  filter(token %in% contrastive_terms) %>%
  cast_sparse(doc_id, token, tf_idf)


cat("New contrastive TF-IDF matrix dimensions:", dim(tfidf_contrastive), "\n")

head(contrast_scores, 20)








library(dplyr)
library(Matrix)
library(stats)    
library(factoextra)  


doc_ids <- as.integer(rownames(tfidf_contrastive))
labels_ordered <- labels %>% 
  arrange(doc_id) %>% 
  slice(doc_ids)  #

tfidf_norm <- tfidf_contrastive
tfidf_norm <- as.matrix(tfidf_norm)  
row_sums <- rowSums(tfidf_norm)
row_sums[row_sums == 0] <- 1  
tfidf_norm <- tfidf_norm / row_sums  


set.seed(123)

k <- 2

kmeans_result <- kmeans(tfidf_norm, centers = k, nstart = 25)

kmeans_clusters <- data.frame(
  doc_id = labels_ordered$doc_id,
  Paper_ID = labels_ordered$Paper_ID,
  Title = labels_ordered$Title,
  true_class = labels_ordered$class,
  kmeans_cluster = as.factor(kmeans_result$cluster)
)

cat("K-Means clustering completed (k =", k, ")\n")
print(table(kmeans_clusters$kmeans_cluster, kmeans_clusters$true_class))



dist_matrix <- dist(tfidf_norm, method = "euclidean")

hclust_result <- hclust(dist_matrix, method = "ward.D2")

hier_clusters <- cutree(hclust_result, k = k)

hier_clusters_df <- data.frame(
  doc_id = labels_ordered$doc_id,
  Paper_ID = labels_ordered$Paper_ID,
  Title = labels_ordered$Title,
  true_class = labels_ordered$class,
  hier_cluster = as.factor(hier_clusters)
)

cat("\nAgglomerative Hierarchical clustering completed (k =", k, ")\n")
print(table(hier_clusters_df$hier_cluster, hier_clusters_df$true_class))












library(dplyr)

library(tidytext)

library(tidyr)


get_top_words_per_cluster <- function(cluster_df, cluster_col, tfidf_sparse, n_top = 10) {
  
  
  cluster_df <- cluster_df %>%
    
    mutate(cluster = !!sym(cluster_col))
  
  
  tfidf_tidy <- as.data.frame(as.matrix(tfidf_sparse)) %>%
    
    mutate(doc_id = row_number()) %>%
    
    pivot_longer(-doc_id, names_to = "token", values_to = "tf_idf") %>%
    
    filter(tf_idf > 0)
  
  
  tfidf_with_cluster <- tfidf_tidy %>%
    
    left_join(cluster_df %>% select(doc_id, cluster), by = "doc_id")
  
  
  top_words <- tfidf_with_cluster %>%
    
    group_by(cluster, token) %>%
    
    summarise(mean_tfidf = mean(tf_idf), .groups = "drop") %>%
    
    arrange(cluster, desc(mean_tfidf)) %>%
    
    group_by(cluster) %>%
    
    slice_head(n = n_top) %>%
    
    arrange(cluster, desc(mean_tfidf))
  
  return(top_words)
  
}


kmeans_top_words <- get_top_words_per_cluster(
  
  cluster_df = kmeans_clusters,
  
  cluster_col = "kmeans_cluster",
  
  tfidf_sparse = tfidf_contrastive,
  
  n_top = 10
  
)

cat("Top 10 words per K-means cluster:\n")

print(kmeans_top_words)


hier_top_words <- get_top_words_per_cluster(
  
  cluster_df = hier_clusters_df,
  
  cluster_col = "hier_cluster",
  
  tfidf_sparse = tfidf_contrastive,
  
  n_top = 10
  
)

cat("\n\nTop 10 words per Hierarchical cluster:\n")

print(hier_top_words)













library(wordcloud)

library(ggplot2)

library(factoextra)

library(dplyr)


tfidf_mat <- as.matrix(tfidf_contrastive)

tfidf_norm <- tfidf_mat / rowSums(tfidf_mat)

tfidf_norm[rowSums(tfidf_mat) == 0, ] <- 0


for(cl in 1:2) {
  
  words <- kmeans_top_words %>% filter(cluster == cl)
  
  wordcloud(words$token, words$mean_tfidf, min.freq = 0,
            
            colors = c("blue", "darkblue"), scale = c(3, 0.5),
            
            main = paste("K-means Cluster", cl))
  
}


ggplot(kmeans_top_words, aes(x = reorder(token, mean_tfidf), y = mean_tfidf)) +
  
  geom_bar(stat = "identity", fill = "steelblue") +
  
  coord_flip() +
  
  facet_wrap(~ cluster, scales = "free_y") +
  
  labs(title = "Top 10 Words per K-means Cluster", x = "Word", y = "Avg TF-IDF") +
  
  theme_minimal()


pca <- prcomp(tfidf_norm, scale. = FALSE)

fviz_cluster(list(data = pca$x[,1:2], cluster = kmeans_clusters$kmeans_cluster),
             
             geom = "point", ellipse.type = "convex", show.clust.cent = TRUE,
             
             palette = "jco", ggtheme = theme_minimal(),
             
             main = "K-means Clusters (PCA)")



for(cl in 1:2) {
  
  words <- hier_top_words %>% filter(cluster == cl)
  
  wordcloud(words$token, words$mean_tfidf, min.freq = 0,
            
            colors = c("red", "darkred"), scale = c(3, 0.5),
            
            main = paste("Hierarchical Cluster", cl))
  
}


ggplot(hier_top_words, aes(x = reorder(token, mean_tfidf), y = mean_tfidf)) +
  
  geom_bar(stat = "identity", fill = "darkred") +
  
  coord_flip() +
  
  facet_wrap(~ cluster, scales = "free_y") +
  
  labs(title = "Top 10 Words per Hierarchical Cluster", x = "Word", y = "Avg TF-IDF") +
  
  theme_minimal()


fviz_cluster(list(data = pca$x[,1:2], cluster = hier_clusters_df$hier_cluster),
             
             geom = "point", ellipse.type = "convex", show.clust.cent = TRUE,
             
             palette = "Set1", ggtheme = theme_minimal(),
             
             main = "Hierarchical Clusters (PCA)")


fviz_dend(hclust_result, k = 2, cex = 0.5, color_labels_by_k = TRUE,
          
          rect = TRUE, rect_fill = TRUE, rect_border = "jco",
          
          main = "Hierarchical Clustering Dendrogram")
















