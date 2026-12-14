# 11/12/2026
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 13 - MapReduce Phases, Combiners and Partitioners in R
# Data: weather and flights (nycflights13)
# ============================================================================
suppressPackageStartupMessages(library(nycflights13))
cat("EXPERIMENT 13 - MapReduce Phases, Combiners and Partitioners in R\n")
cat("=================================================================\n\n")
wx <- as.data.frame(weather[, c("origin", "month", "temp")])
cat("Weather records:", nrow(wx), "| airports:", paste(unique(wx$origin), collapse = ", "), "\n")

# ---- Step 1: input splits and the map phase ----
n_splits <- 6
split_id <- cut(seq_len(nrow(wx)), n_splits, labels = FALSE)
splits <- split(wx, split_id)
cat("\n[1] Records per input split:", sapply(splits, nrow), "\n")
mapper <- function(chunk) {
  chunk <- chunk[!is.na(chunk$temp), ]
  data.frame(key = sprintf("%s-%02d", chunk$origin, chunk$month), value = chunk$temp)
}
mapped <- lapply(splits, mapper)
cat("Pairs emitted by each mapper:", sapply(mapped, nrow), "\n")
cat("First pairs from mapper 1:\n"); print(head(mapped[[1]], 4), row.names = FALSE)

# ---- Step 2: shuffle-sort and reduce ----
pairs <- do.call(rbind, mapped)
pairs <- pairs[order(pairs$key), ]
groups <- split(pairs$value, pairs$key)
cat("\n[2] After shuffle-sort:", length(groups), "keys; values for key 'EWR-01' (first 8):\n")
print(head(groups[["EWR-01"]], 8))
reducer <- function(v) c(max = Reduce(max, v), min = Reduce(min, v),
                         mean = Reduce(`+`, v) / length(v), n = length(v))
result <- t(sapply(groups, reducer))
cat("Reducer output (first 6 keys, temperature in F):\n"); print(round(head(result, 6), 2))
check <- aggregate(temp ~ origin + month, data = wx, FUN = mean)
cat("Means match aggregate():", isTRUE(all.equal(unname(result[, "mean"]),
                                                 check$temp[order(sprintf("%s-%02d", check$origin, check$month))])), "\n")

# ---- Step 3: combiners - the wrong way and the right way ----
combiner_avg <- function(m) {                     # WRONG: emits local averages
  a <- tapply(m$value, m$key, mean); data.frame(key = names(a), value = as.vector(a))
}
combiner_sumcount <- function(m) {                # RIGHT: emits (sum, count)
  s <- tapply(m$value, m$key, sum); n <- tapply(m$value, m$key, length)
  data.frame(key = names(s), sum = as.vector(s), count = as.vector(n))
}
c_avg <- do.call(rbind, lapply(mapped, combiner_avg))
mean_of_means <- tapply(c_avg$value, c_avg$key, mean)
c_sc <- do.call(rbind, lapply(mapped, combiner_sumcount))
true_mean <- tapply(c_sc$sum, c_sc$key, sum) / tapply(c_sc$count, c_sc$key, sum)
cmp <- data.frame(key = names(true_mean), true_mean = as.vector(true_mean),
                  avg_of_avgs = as.vector(mean_of_means[names(true_mean)]))
cmp$error <- cmp$avg_of_avgs - cmp$true_mean
spread <- table(c_avg$key)
cat("\n[3] Keys that span more than one split:", sum(spread > 1), "\n")
cat("Keys where averaging the averages is wrong:\n")
print(head(cmp[abs(cmp$error) > 1e-9, ], 8), digits = 4, row.names = FALSE)
cat("Sum/count combiner equals the true mean for every key:",
    isTRUE(all.equal(as.vector(true_mean), unname(result[, "mean"]))), "\n")

# ---- Step 4: intermediate data with and without combining ----
in_mapper <- function(chunk) {                    # in-mapper combining with a hash map
  h <- new.env(hash = TRUE)
  chunk <- chunk[!is.na(chunk$temp), ]
  keys <- sprintf("%s-%02d", chunk$origin, chunk$month)
  for (i in seq_along(keys)) {
    cur <- h[[keys[i]]]
    h[[keys[i]]] <- if (is.null(cur)) c(chunk$temp[i], 1) else cur + c(chunk$temp[i], 1)
  }
  data.frame(key = ls(h), sum = sapply(ls(h), function(k) h[[k]][1]),
             count = sapply(ls(h), function(k) h[[k]][2]), row.names = NULL)
}
im <- do.call(rbind, lapply(splits, in_mapper))
cat("\n[4] Pairs sent to the shuffle:\n")
shuffle <- data.frame(method = c("no combiner", "combiner (sum, count)", "in-mapper combining"),
                      pairs = c(nrow(pairs), nrow(c_sc), nrow(im)),
                      size_KB = round(c(object.size(pairs), object.size(c_sc), object.size(im)) / 1024, 1))
print(shuffle, row.names = FALSE)
cat("In-mapper result equals reducer result:",
    isTRUE(all.equal(as.vector(tapply(im$sum, im$key, sum) / tapply(im$count, im$key, sum)),
                     unname(result[, "mean"]))), "\n")

# ---- Step 5: hash partitioner and reducer skew ----
hash_key <- function(k) sum(utf8ToInt(k) * 31^(seq_len(nchar(k)) - 1)) %% 2147483647
partition <- function(keys, R) sapply(keys, hash_key) %% R + 1
fl_keys <- flights$dest
dest_counts <- sort(table(fl_keys), decreasing = TRUE)
cat("\n[5] Flights:", length(fl_keys), "records, keyed by", length(dest_counts), "destinations\n")
cat("Busiest destinations:\n"); print(head(dest_counts, 5))
R <- 3
part_of_key <- partition(names(dest_counts), R)
load <- tapply(as.vector(dest_counts), part_of_key, sum)
cat("Records per reducer (3 reducers):", load, "\n")
cat(sprintf("Imbalance (max / mean load) = %.2f\n", max(load) / mean(load)))
cat("Keys per reducer:", table(part_of_key), "\n")
cat("Busiest destination on each reducer:",
    tapply(names(dest_counts), part_of_key, function(z) z[1]), "\n")

reducer_load <- function(counts, R) {               # records per reducer under the hash partitioner
  l <- tapply(as.vector(counts), factor(partition(names(counts), R), levels = 1:R), sum)
  ifelse(is.na(l), 0, l)
}
salt <- function(keys, hot, R) ifelse(keys %in% hot, paste0(keys, "#", seq_along(keys) %% R + 1), keys)
greedy_load <- function(counts, R) {               # load-aware: biggest key to the emptiest reducer
  l <- numeric(R)
  for (v in as.vector(counts)) { j <- which.min(l); l[j] <- l[j] + v }
  l
}
imb <- function(l) max(l) / mean(l)
hot <- names(dest_counts)[1:10]
skew <- do.call(rbind, lapply(c(3, 6, 12, 20, 30), function(R) data.frame(
  reducers = R,
  plain_hash = imb(reducer_load(dest_counts, R)),
  salted_top10 = imb(reducer_load(table(salt(fl_keys, hot, R)), R)),
  load_aware = imb(greedy_load(dest_counts, R)),
  ORD_vs_mean_load = as.vector(dest_counts[1]) / (length(fl_keys) / R))))
cat("\nImbalance (max / mean load) as the number of reducers grows:\n")
print(skew, digits = 3, row.names = FALSE)
cat("With 3 reducers the plain hash is already close to even. With 20 or more, one hot key\n",
    "(ORD) carries more than an average reducer's share, so only splitting the key helps.\n", sep = "")
R20 <- 20
l_plain <- reducer_load(dest_counts, R20)
l_salt <- reducer_load(table(salt(fl_keys, hot, R20)), R20)
l_greedy <- greedy_load(dest_counts, R20)
cat(sprintf("\n20 reducers - busiest reducer: plain hash %d | salted %d | load-aware %d records\n",
            max(l_plain), max(l_salt), max(l_greedy)))
cat("(After salting, a second small job merges the sub-keys, e.g. ORD#1..ORD#20 -> ORD.)\n")
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
ylim <- c(0, max(l_plain) * 1.05)
barplot(load, names.arg = paste0("R", 1:R), col = "grey70", ylab = "Records", main = "3 reducers, plain hash")
barplot(l_plain, names.arg = 1:R20, col = "salmon", ylim = ylim, ylab = "Records", las = 2,
        main = "20 reducers, plain hash")
abline(h = mean(l_plain), lty = 2)
barplot(l_salt, names.arg = 1:R20, col = "darkseagreen", ylim = ylim, ylab = "Records", las = 2,
        main = "20 reducers, top 10 keys salted")
abline(h = mean(l_salt), lty = 2)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
