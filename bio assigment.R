# sequences
wt <- "ATGCGTACGGT"
mut <- "ATGCCTACGGT"

# similarity
w <- strsplit(wt, "")[[1]]
m <- strsplit(mut, "")[[1]]
sim <- sum(w == m) / length(w)
sim

# data
set.seed(123)
x <- matrix(sample(1:20, 48, replace=TRUE), 12)

x[3,1] <- NA
x[8,4] <- NA

# remove low genes
s <- rowSums(x, na.rm=TRUE)
x <- x[s > 10, ]

# replace NA
for(i in 1:nrow(x)){
  x[i, is.na(x[i,])] <- mean(x[i,], na.rm=TRUE)
}

# normalize
lib <- colSums(x)
cpm <- t(t(x)/lib)*1e6

# log
logx <- log2(cpm+1)

# scale
z <- t(scale(t(logx)))

# plot
par(mfrow=c(1,2))
boxplot(x)
boxplot(z)

