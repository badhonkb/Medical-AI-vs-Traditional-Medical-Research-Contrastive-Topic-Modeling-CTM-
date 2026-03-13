

# tm
if (!require("tm")) {
  install.packages("tm", dependencies = TRUE)
  library(tm)
}

# slam
if (!require("slam")) {
  install.packages("slam", dependencies = TRUE)
  library(slam)
}

# cluster
if (!require("cluster")) {
  install.packages("cluster", dependencies = TRUE)
  library(cluster)
}

# ggplot2
if (!require("ggplot2")) {
  install.packages("ggplot2", dependencies = TRUE)
  library(ggplot2)
}

# wordcloud
if (!require("wordcloud")) {
  install.packages("wordcloud", dependencies = TRUE)
  library(wordcloud)
}

# factoextra
if (!require("factoextra")) {
  install.packages("factoextra", dependencies = TRUE)
  library(factoextra)
}

# RColorBrewer
if (!require("RColorBrewer")) {
  install.packages("RColorBrewer", dependencies = TRUE)
  library(RColorBrewer)
}

# gridExtra
if (!require("gridExtra")) {
  install.packages("gridExtra", dependencies = TRUE)
  library(gridExtra)
}

# grid
if (!require("grid")) {
  install.packages("grid")
  library(grid)
}

# png
if (!require("png")) {
  install.packages("png")
  library(png)
}


# =========================
# STEP 1: Load Datasets
# =========================
AI_Medical <- read.csv(
  "C:/Users/bbadh/Downloads/Data Science Final/Medical_AI.csv",
  stringsAsFactors = FALSE
)

Traditional_Medical <- read.csv(
  "C:/Users/bbadh/Downloads/Data Science Final/Traditional_Medical_Research.csv",
  stringsAsFactors = FALSE
)

cat("Dataset loaded successfully!\n")
cat("AI Medical papers:", nrow(AI_Medical), "\n")
cat("Traditional papers:", nrow(Traditional_Medical), "\n\n")

# =========================
# STEP 2: Extract Text
# =========================
foreground_text <- AI_Medical$Abstract
background_text <- Traditional_Medical$Abstract

# =========================
# STEP 3: Create Corpora
# =========================
corpus_fg <- VCorpus(VectorSource(foreground_text))
corpus_bg <- VCorpus(VectorSource(background_text))

# =========================
# STEP 4: Text Preprocessing
# =========================
clean_corpus <- function(corpus) {
  corpus <- tm_map(corpus, content_transformer(tolower))
  corpus <- tm_map(corpus, removePunctuation)
  corpus <- tm_map(corpus, removeNumbers)
  corpus <- tm_map(corpus, removeWords, stopwords("english"))
  corpus <- tm_map(corpus, stripWhitespace)
  return(corpus)
}

corpus_fg <- clean_corpus(corpus_fg)
corpus_bg <- clean_corpus(corpus_bg)



# =========================
# STEP 5: Combine Corpora (CTM RULE)
# =========================
combined_corpus <- c(corpus_fg, corpus_bg)

# =========================
# STEP 6: TF-IDF Vectorization
# =========================
dtm_counts <- DocumentTermMatrix(
  combined_corpus,
  control = list(wordLengths = c(3, Inf))
)

cat("Initial DTM dimensions:", dim(dtm_counts), "\n")
dtm_counts <- removeSparseTerms(dtm_counts, 0.95)
cat("After removing sparse terms:", dim(dtm_counts), "\n\n")

dtm_tfidf <- weightTfIdf(dtm_counts, normalize = TRUE)
tfidf_matrix <- as.matrix(dtm_tfidf)

# =========================
# STEP 7: Contrastive Feature Selection (CORE CTM)
# =========================
n_fg <- length(corpus_fg)
n_bg <- length(corpus_bg)

dtm_fg <- tfidf_matrix[1:n_fg, ]
dtm_bg <- tfidf_matrix[(n_fg + 1):(n_fg + n_bg), ]

fg_mean <- colMeans(dtm_fg)
bg_mean <- colMeans(dtm_bg)
fg_mean

lambda <- 1.5   

contrast_score <- fg_mean - lambda * bg_mean

top_N <- 100
top_fg_words <- names(sort(contrast_score, decreasing = TRUE))[1:top_N]
top_bg_words <- names(sort(contrast_score, decreasing = FALSE))[1:top_N]

cat("Top 5 AI-specific terms:\n")
print(head(sort(contrast_score, decreasing = TRUE), 5))
cat("\nTop 5 Traditional-specific terms:\n")
print(head(sort(contrast_score, decreasing = FALSE), 5))
cat("\n")

contrastive_terms <- unique(c(top_fg_words, top_bg_words))

dtm_contrastive <- tfidf_matrix[, contrastive_terms]

cat("Contrastive features selected:", length(contrastive_terms), "terms\n\n")

# =========================
# STEP 8: Word-Level Matrix Preparation
# =========================
word_matrix <- t(dtm_contrastive)

cat("Word matrix created:\n")
cat("  Rows (words):", nrow(word_matrix), "\n")
cat("  Columns (documents):", ncol(word_matrix), "\n\n")

# =========================
# STEP 8: Word-Level Matrix Normalization (CORRECT)
# =========================

row_norm <- sqrt(rowSums(word_matrix^2))
word_matrix_norm <- word_matrix / row_norm
word_matrix_norm[is.na(word_matrix_norm)] <- 0

cat("Normalization applied (Row-wise L2 normalization)\n\n")


# =========================
# STEP 9: K-Means Clustering (WORDS)
# =========================
set.seed(123)
k <- 5

cat("Running K-means clustering with k =", k, "\n")
kmeans_result <- kmeans(word_matrix_norm, centers = k, nstart = 30)

cat("K-means completed!\n")
cat("Cluster sizes:", table(kmeans_result$cluster), "\n\n")

# =========================
# STEP 10: Hierarchical Clustering (WORDS)
# =========================
cat("Running Hierarchical clustering...\n")
dist_mat <- dist(word_matrix_norm)
hc <- hclust(dist_mat, method = "ward.D2")
hc_clusters <- cutree(hc, k = k)

cat("Hierarchical clustering completed!\n")
cat("Cluster sizes:", table(hc_clusters), "\n\n")

# AI vs Traditional label per word
word_type <- ifelse(contrast_score[rownames(word_matrix_norm)] > 0,
                    "AI", "Traditional")

word_colors <- ifelse(word_type == "AI", "blue", "red")
names(word_colors) <- rownames(word_matrix_norm)


#Top 10 word per claster
clusters <- kmeans_result$cluster
cluster_words <- split(names(clusters), clusters)


top_words_cluster <- function(words, n = 10) {
  
  scores <- abs(contrast_score[words])
  
  # remove NA contrast scores
  scores <- scores[!is.na(scores)]
  
  # take only available words
  names(sort(scores, decreasing = TRUE))[1:min(n, length(scores))]
}



top10_per_cluster <- lapply(cluster_words, top_words_cluster)
top10_per_cluster


clustershc <- hc_clusters
cluster_words_hc <- split(names(clustershc), clustershc)

top10_hierarchical <- lapply(cluster_words_hc, top_words_cluster)
top10_hierarchical









library(gridExtra)
library(grid)
library(wordcloud)
install.packages("png")   # Install package
library(png)              # Load package


# Prepare 5 plots
plots <- list()

for (i in 1:k) {
  words <- cluster_words[[i]]
  freq  <- abs(contrast_score[words])
  cols <- word_colors[words]
  
  # create temporary graphic device
  tmp <- tempfile()
  png(tmp, width=600, height=600)
  par(mar=c(0,0,2,0))  # reduce margins
  wordcloud(words, freq=freq, colors=cols, scale=c(4,0.8), random.order=FALSE)
  title(paste("Cluster", i))
  dev.off()
  
  # read back as raster
  img <- png::readPNG(tmp)
  plots[[i]] <- grid::rasterGrob(img, interpolate=TRUE)
}

# arrange 5 cluster wordclouds in grid
gridExtra::grid.arrange(grobs=plots, ncol=2)




#Bar plot

par(mfrow=c(3,2), mar=c(5,8,4,2))  # layout 3x2 for 5 clusters

for (i in 1:k) {
  words <- top10_per_cluster[[i]]
  scores <- abs(contrast_score[words])
  cols <- word_colors[words]
  
  barplot(scores,
          names.arg = words,
          las = 2,
          col = cols,
          main = paste("Top 10 Words - Cluster", i),
          cex.names = 0.8)
}

par(mfrow=c(1,1))  # reset

#PCA
pca_res <- prcomp(word_matrix_norm, scale. = FALSE)

pca_df <- data.frame(
  PC1 = pca_res$x[,1],
  PC2 = pca_res$x[,2],
  Cluster = factor(kmeans_result$cluster),
  Type = word_type
)

ggplot(pca_df, aes(PC1, PC2, color = Type, shape = Cluster)) +
  geom_point(size = 3) +
  scale_color_manual(values = c("AI" = "blue", "Traditional" = "red")) +
  scale_shape_manual(values = c(15,16,17,18,8)) +  # 5 different symbols
  theme_minimal() +
  ggtitle("PCA of Contrastive Words (AI vs Traditional)")

#Dendogram
# =========================
# STEP 17: Dendrogram (WORDS)
# =========================

# hc = hierarchical clustering result from STEP 10
# word_type = "AI"/"Traditional" label for each word
# k = number of clusters

# Plot dendrogram without labels for clarity
plot(hc,
     labels = rownames(word_matrix_norm),
     cex = 0.5,
     hang = -1)














# Prepare 5 plots
plots <- list()

for (i in 1:k) {
  words <- cluster_words[[i]]
  freq  <- abs(contrast_score[words])
  cols <- word_colors[words]
  
  # create temporary graphic device
  tmp <- tempfile()
  png(tmp, width=600, height=600)
  par(mar=c(0,0,2,0))  # reduce margins
  wordcloud(words, freq=freq, colors=cols, scale=c(4,0.8), random.order=FALSE)
  title(paste("Cluster", i))
  dev.off()
  
  # read back as raster
  img <- png::readPNG(tmp)
  plots[[i]] <- grid::rasterGrob(img, interpolate=TRUE)
}

# arrange 5 cluster wordclouds in grid
gridExtra::grid.arrange(grobs=plots, ncol=2)




#Bar plot

par(mfrow=c(3,2), mar=c(5,8,4,2))  # layout 3x2 for 5 clusters

for (i in 1:k) {
  words <- top10_hierarchical[[i]]
  scores <- abs(contrast_score[words])
  cols <- word_colors[words]
  
  barplot(scores,
          names.arg = words,
          las = 2,
          col = cols,
          main = paste("Top 10 Words - Cluster", i),
          cex.names = 0.8)
}

par(mfrow=c(1,1))  # reset

#PCA
pca_res <- prcomp(word_matrix_norm, scale. = FALSE)

pca_df <- data.frame(
  PC1 = pca_res$x[,1],
  PC2 = pca_res$x[,2],
  Cluster = factor(hc_clusters),
  Type = word_type
)

ggplot(pca_df, aes(PC1, PC2, color = Type, shape = Cluster)) +
  geom_point(size = 3) +
  scale_color_manual(values = c("AI" = "blue", "Traditional" = "red")) +
  scale_shape_manual(values = c(15,16,17,18,8)) +  # 5 different symbols
  theme_minimal() +
  ggtitle("PCA of Contrastive Words (AI vs Traditional)")

