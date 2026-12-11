#Text mining assignment
#install.packages("jsonlite")

#===========================DATA LOADING===================================
library(jsonlite)

json_data <- fromJSON("TVs-all-merged.json", simplifyVector = FALSE)

#str(json_data)

#===========================DATA CLEANING=========================================
#Flatten: one list with all products (the group names are dropped)
products <- unname(unlist(json_data, recursive = FALSE))
length(products)


#Extract the modelID of every product into a separate vector
modelID <- sapply(products, function(p) p$modelID)
#Check if it got all of the ModelID's
length(modelID)

#Remove the modelID from the product data 
products <- lapply(products, function (p) {
  p$modelID <- NULL
  p
})
#str(products)

#Make the titles all lowercase
titles <- sapply(products, function(p) p$title)
titles <- tolower(titles)

#Remove shop names from the title
shop_names <- c("newegg.com", "best buy", "thenerds.net", "amazon.com")

#Replace each shop name with a space
for(s in shop_names) {
  titles <- gsub(s, " ", titles, fixed = TRUE)
}

#Backslash removal
titles <- gsub("\\", "", titles, fixed=TRUE)
#1. Unify and glue Inch
inch_pattern <- "(?<![a-z0-9])([0-9]+\\.?[0-9]*)\\s*-?\\s*(?:\"|(?:inches|inch)(?![a-z]))"
titles <- gsub(inch_pattern, "\\1inch ", titles, perl = TRUE)

#2. Unify and glue Hertz
hz_pattern <- "(?<![a-z0-9])([0-9]+\\.?[0-9]*)\\s*-?\\s*(?:hertz|hz)(?![a-z])"
titles <- gsub(hz_pattern, "\\1hz ", titles, perl = TRUE)

#3. Replace punctuation with a space
titles <- gsub("[^a-z0-9.]", " ", titles)

#4. Remove dots that are not between two digits
titles <- gsub("(?<![0-9])\\.|\\.(?![0-9])", " ", titles, perl = TRUE)

#5. Collapse extra spaces and trim the ends
titles <- trimws(gsub("\\s+", " ", titles))

#6. Check
#head(titles,80)
#length(titles)

#===========================Within-word character shingles============================
# Number of characters per shingle
n <- 5

#Features of ONE tile: shingles inside each word, short words kept whole
make_features <- function(title, n) {
  words <- strsplit(title, " ", fixed = TRUE) [[1]]
  words <- words[words != ""] #drop empty words, if any
  feats <- character(0)
  for (w in words) {
    leng <- nchar(w)
    if (leng >= n) {
      starts <- 1:(leng -n +1)
      feats <- c(feats, substring(w, starts, starts + n -1))
    } else{
      feats <- c(feats,w)        #short words stay whole
    }
  }
  unique(feats)       #a set: duplicates count once
}

#Apply to every title: a list with one feature set per product
feature_sets_full <- lapply(titles, make_features, n = n)        # unfiltered sets

#======================= Remove very common shingles ======================
doc_freq <- table(unlist(feature_sets_full))      # in how many titles does each shingle occur?
max_df   <- 0.10 * length(feature_sets_full)      # drop shingles found in > 10% of titles
common   <- names(doc_freq)[doc_freq > max_df]
length(common)                                    #number of removed shingles

feature_sets <- lapply(feature_sets_full, function(f) setdiff(f, common))
empty <- which(lengths(feature_sets) == 0)
length(empty)                                     # titles with only common shingles
feature_sets[empty] <- feature_sets_full[empty]   # fall back to the full set for those
sum(lengths(feature_sets) == 0)                   # must be 0
  
#============================== MinHash signatures ==============================
hf <- 120                 # Number of hash functions
set.seed(12345)            # same random numbers every run

#1. Number the features
all_features <- unique(unlist(feature_sets))
n_features <- length(all_features)
n_features                  # number of unique shingles 

#For each product: the row numbers of its shingles
feature_rows <- lapply(feature_sets, function(f) match(f, all_features))

#2. Hash functions: h(row) = (a * row + b) mod p
p <- 1000003                                      # a prime number larger than the number of features
stopifnot(p>n_features)
hash_a <- sample(1: (p -1), hf)                        # random a for each hash function
hash_b <- sample(0: (p-1), hf, replace = TRUE)         # random b for each hash function

#3. Signature matrix: hf rows (hash functions) * products (columns)
n_products <- length(feature_sets)
signatures <- matrix(0, nrow = hf, ncol = n_products)

H <- (outer(hash_a, 1:n_features) + hash_b) %% p   #hash all shingles once

for (j in 1:n_products) {
  rows <- feature_rows[[j]]
  h <- H[, rows, drop = FALSE]                    #Look up the values in H
  signatures[, j] <- apply(h, 1, min)              #Smallest value per hash function
}

#4. Checks
dim(signatures)                                     #Should be 120 x 1624

# A true duplicate pair versus a random pair
dup_id <- names(which(table(modelID) >= 2)) [1]
d <- which(modelID == dup_id)
mean(signatures[, d[1]]== signatures[, d[2]])         # Duplicate pair should be high

set.seed(1)
check <- sample(n_products, 2)
mean(signatures[, check[1]] == signatures[, check[2]])       # random pair: should be low


#======================= Jaccard similarity ===============================
jaccard <- function(x, y) length(intersect(x, y)) / length(union(x, y))

#======================= LSH banding as a function ========================
# idx = the product numbers you want to search in (e.g. a training set)
lsh_candidates <- function(idx, b, r) {
  stopifnot(b * r == nrow(signatures))
  idx <- sort(idx)
  keys <- numeric(0)
  for (band in 1:b) {
    rows <- ((band - 1) * r + 1):(band * r)
    band_keys <- apply(signatures[rows, idx, drop = FALSE], 2, paste, collapse = "_")
    groups <- split(idx, band_keys)
    groups <- groups[lengths(groups) >= 2]
    for (g in groups) {
      pr <- combn(g, 2)
      keys <- c(keys, pr[1, ] * 10000 + pr[2, ])   # one number per pair
    }
  }
  keys <- unique(keys)
  data.frame(p1 = keys %/% 10000, p2 = keys %% 10000)
}

#======================= Screen size from the title ======================
# All sizes in a cleaned title, e.g. "29inch" -> 29, "28.5inch" -> 29
extract_sizes <- function(title) {
  m <- regmatches(title, gregexpr("[0-9]+\\.?[0-9]*inch", title))[[1]]
  s <- as.numeric(sub("inch", "", m, fixed = TRUE))
  unique(floor(s + 0.5))          # round half up (round(28.5) would give 28)
}
sizes <- lapply(titles, extract_sizes)
sum(lengths(sizes) == 0)          # titles without any size

# Size rule: if both titles have sizes and none is shared -> not the same TV
size_ok <- function(i, j) {
  si <- sizes[[i]]; sj <- sizes[[j]]
  if (length(si) == 0 || length(sj) == 0) return(TRUE)   # unknown: do not reject
  length(intersect(si, sj)) > 0
}

#======================= Model codes from the title ======================
extract_codes <- function(title) {
  w <- strsplit(title, " ", fixed = TRUE)[[1]]
  w <- w[grepl("[a-z]", w) & grepl("[0-9]", w) & nchar(w) >= 4]
  w <- w[!grepl("^[0-9.]+(inch|hz|p|d|w|k|hd)$", w)]   # drop 120hz, 1080p, 46inch...
  unique(w)
}
codes <- lapply(titles, extract_codes)

code_match <- function(i, j) length(intersect(codes[[i]], codes[[j]])) > 0
code_conflict <- function(i, j) {
  length(codes[[i]]) > 0 && length(codes[[j]]) > 0 && !code_match(i, j)
}

#======================= Spec agreement features ============================
first_match <- function(pattern) {
  sapply(titles, function(x) {
    m <- regmatches(x, regexpr(pattern, x))
    if (length(m) == 0) NA_character_ else m
  }, USE.NAMES = FALSE)
}
resolution <- first_match("(480|720|1080|2160)p")
refresh    <- first_match("[0-9]+hz")
brand      <- sapply(titles, function(x) strsplit(sub("^refurbished ", "", x), " ")[[1]][1],
                     USE.NAMES = FALSE)
agree <- function(a, b) ifelse(is.na(a) | is.na(b), 0, ifelse(a == b, 1, -1))

#======================= Candidates + labels from gold ====================
prepare_pairs <- function(idx, b, r) {
  cand <- lsh_candidates(idx, b, r)
  cand$is_dup  <- modelID[cand$p1] == modelID[cand$p2]
  cand$sim     <- mapply(function(i, j) jaccard(feature_sets[[i]], feature_sets[[j]]),
                         cand$p1, cand$p2)
  cand$size_ok <- mapply(size_ok, cand$p1, cand$p2)
  
  cand$code_match    <- mapply(code_match,    cand$p1, cand$p2)
  cand$code_conflict <- mapply(code_conflict, cand$p1, cand$p2)
  
  cand$brand_agree <- agree(brand[cand$p1],      brand[cand$p2])
  cand$res_agree   <- agree(resolution[cand$p1], resolution[cand$p2])
  cand$hz_agree    <- agree(refresh[cand$p1],    refresh[cand$p2])
  
  # all real duplicate pairs inside idx (same-shop pairs included)
  groups    <- split(idx, modelID[idx])
  total_dup <- sum(sapply(groups, function(g) choose(length(g), 2)))
  
  list(cand = cand, total_dup = total_dup, n_products = length(idx))
}
#======================= Scores ===========================================
f1 <- function(p, r) if (is.na(p) || is.na(r) || p + r == 0) 0 else 2 * p * r / (p + r)

score_pairs <- function(pp, threshold) {
  cand <- pp$cand
  n_comp <- nrow(cand)
  found  <- sum(cand$is_dup)                       # real duplicates among candidates
  
  # LSH step
  PQ <- found / n_comp
  PC <- found / pp$total_dup
  F1star <- f1(PQ, PC)
  fraction <- n_comp / choose(pp$n_products, 2)
  
  # Final decision: candidate with sim >= threshold is called a duplicate
  pred <- cand$sim >= threshold
  TP <- sum(pred & cand$is_dup)
  precision <- if (sum(pred) > 0) TP / sum(pred) else 0
  recall    <- TP / pp$total_dup
  F1 <- f1(precision, recall)
  
  data.frame(Comparisons = n_comp, Fraction = fraction,
             PQ = PQ, PC = PC, F1star = F1star,
             Precision = precision, Recall = recall, F1 = F1)
}


#======================= Final decision with threshold + size rule =======
score_decision <- function(pp, threshold, use_size, use_code = FALSE) {
  cand <- pp$cand
  pred <- if (use_code) cand$code_match else cand$sim >= threshold
  if (use_size) pred <- pred & cand$size_ok
  TP <- sum(pred & cand$is_dup)
  precision <- if (sum(pred) > 0) TP / sum(pred) else 0
  recall    <- TP / pp$total_dup
  data.frame(Threshold = threshold, UseSize = use_size,
             Precision = precision, Recall = recall,
             F1 = f1(precision, recall))
}

fit_and_score <- function(pp_train, pp_test) {
  tr <- pp_train$cand; te <- pp_test$cand
  m <- glm(is_dup ~ sim + size_ok + code_match + code_conflict +
             brand_agree + res_agree + hz_agree,
           data = tr, family = binomial)
  p_tr <- predict(m, tr, type = "response")
  grid <- seq(0.05, 0.95, by = 0.05)
  f_tr <- sapply(grid, function(t) {
    pred <- p_tr >= t
    TP <- sum(pred & tr$is_dup)
    f1(if (sum(pred) > 0) TP / sum(pred) else 0, TP / pp_train$total_dup)
  })
  t_best <- grid[which.max(f_tr)]
  pred <- predict(m, te, type = "response") >= t_best
  TP <- sum(pred & te$is_dup)
  precision <- if (sum(pred) > 0) TP / sum(pred) else 0
  recall <- TP / pp_test$total_dup
  data.frame(Precision = precision, Recall = recall, F1 = f1(precision, recall))
}


#==========================Bootstrap=============================
settings <- list(c(6,20), c(8,15), c(10,12), c(12,10), c(15,8), 
                 c(20,6), c(24,5), c(30,4), c(40,3), c(60,2))
B <- 10
set.seed(2024)
boots <- lapply(1:B, function(i) {
  tr <- unique(sample(n_products, n_products, replace = TRUE))
  list(train = tr, test = setdiff(1:n_products, tr))
})

all_res <- data.frame()
for (s in settings) {
  for (bs in 1:B) {
    pp_train <- prepare_pairs(boots[[bs]]$train, s[1], s[2])
    pp_test  <- prepare_pairs(boots[[bs]]$test,  s[1], s[2])
    
    lsh  <- score_pairs(pp_test, 0.5)      # threshold doesn't affect PQ/PC/F1*
    rule <- score_decision(pp_test, 0, use_size = FALSE, use_code = TRUE)
    lr   <- fit_and_score(pp_train, pp_test)
    
    all_res <- rbind(all_res, data.frame(
      Bands = s[1], Rows = s[2], Bootstrap = bs,
      Fraction = lsh$Fraction, PQ = lsh$PQ, PC = lsh$PC, F1star = lsh$F1star,
      F1_rule = rule$F1, Precision = lr$Precision, Recall = lr$Recall, F1 = lr$F1))
  }
}
summary_tbl <- aggregate(
  cbind(Fraction, PQ, PC, F1star, F1_rule, Precision, Recall, F1) ~ Bands + Rows,
  data = all_res, FUN = mean)
summary_tbl <- summary_tbl[order(summary_tbl$Fraction), ]
summary_tbl$t <- (1/summary_tbl$Bands)^(1/summary_tbl$Rows)
print(summary_tbl)

#Save the summary table
tab <- data.frame(
  b      = summary_tbl$Bands,
  r      = summary_tbl$Rows,
  t      = sprintf("%.3f", summary_tbl$t),
  Frac   = sprintf("%.3f", summary_tbl$Fraction * 100),   # as a percentage
  PQ     = sprintf("%.3f", summary_tbl$PQ),
  PC     = sprintf("%.3f", summary_tbl$PC),
  F1star = sprintf("%.3f", summary_tbl$F1star),
  F1rule = sprintf("%.3f", summary_tbl$F1_rule),
  F1lr   = sprintf("%.3f", summary_tbl$F1)
)

rows <- apply(tab, 1, function(x) paste(paste(trimws(x), collapse = " & "), "\\\\"))
writeLines(rows, "table_rows.tex")

#======================Separate graphs ================================
graphics.off()
pdf("fig_results.pdf", width = 9, height = 4.0)
par(mfrow = c(2, 2), mar = c(3.5, 3.5, 1.5, 0.5), mgp = c(2.2, 0.7, 0), cex = 0.6)

  x <- summary_tbl$Fraction
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))    

# Graph 1: Pair quality
plot(x, summary_tbl$PQ, type = "b", pch = 16, log = "x",
     ylim = c(0, max(summary_tbl$PQ) * 1.1),
     xlab = "Fraction of comparisons (log scale)", ylab = "PQ",
     main = "Pair quality")

# Graph 2: Pair completeness
plot(x, summary_tbl$PC, type = "b", pch = 16, log = "x", ylim = c(0, 1),
     xlab = "Fraction of comparisons (log scale)", ylab = "PC",
     main = "Pair completeness")

# Graph 3: F1*
plot(x, summary_tbl$F1star, type = "b", pch = 16, log = "x",
     ylim = c(0, max(summary_tbl$F1star) * 1.1),
     xlab = "Fraction of comparisons (log scale)", ylab = "F1*",
     main = "F1* (LSH step)")

# Graph 4: F1 (final decision)
plot(x, summary_tbl$F1_rule, type = "b", pch = 16, log = "x",
     ylim = c(0, max(summary_tbl$F1_rule, summary_tbl$F1) * 1.3),
     xlab = "Fraction of comparisons (log scale)", ylab = "F1",
     main = "F1 (final decision)")
lines(x, summary_tbl$F1, type = "b", pch = 17, lty = 2)
legend("top", ncol = 2, bty = "n", cex = 0.8,
       legend = c("Code rule", "Logistic regression"),
       pch = c(16, 17), lty = c(1, 2))

par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)   # reset

dev.off()
