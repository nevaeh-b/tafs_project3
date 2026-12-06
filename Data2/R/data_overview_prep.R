library(Matrix)
# 데이터 불러오기
X <- readMM('tfidf_raw.mtx')
features <- read.csv('features_raw.csv')
metadata <- read.csv('metadata_raw.csv')
colnames(X) <- features$feature
rownames(X) <- metadata$연번
## 1차 전처리
X_clean <- readMM('tfidf_clean.mtx')
features_clean <- read.csv('features_clean.csv')
colnames(X_clean) <- features_clean$feature
rownames(X_clean) <- metadata$연번
## 최종
X_final <- readMM('tfidf_final.mtx')
features_final <- read.csv('features_final.csv')
colnames(X_final) <- features_final$feature
rownames(X_final) <- metadata$연번

# EDA에 필요한 값들
sparsity <- (1 - nnzero(X) / (nrow(X) * ncol(X))) * 100
avg_features <- mean(rowSums(X > 0))
doc_freq <- colSums(X>0)
mean_tfidf <- colMeans(X)
mean_tfidf_nonzero <- colSums(X) / doc_freq
rare_count <- sum(doc_freq == 1)
rare_ratio <- rare_count / length(doc_freq) * 100
top_nonzero <- head(sort(mean_tfidf_nonzero, decreasing = TRUE), 20)
nonzero_table <- data.frame(
  Feature = names(top_nonzero), DF = as.numeric(doc_freq[names(top_nonzero)]),
  Nonzero_Mean_TFIDF = as.numeric(top_nonzero)
)
mean_tfidf_clean <- colMeans(X_clean)
mean_tfidf_final <- colMeans(X_final)
cosine_summary <- readRDS('cosine_summary.rds')
addResourcePath('images', normalizePath('www', mustWork = TRUE))
pair_data <- readRDS('pair_data.rds')