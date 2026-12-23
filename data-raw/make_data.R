# Run from the package root. Real data are transcribed from the cited report;
# the rest is synthetic.
d <- read.csv("data-raw/forward_ela3.csv")
b <- unique(data.frame(page = unlist(d[4:6]), location = unlist(d[7:9])))
forward_ela3_booklet <- data.frame(b[order(b$page), ], row.names = NULL)
stopifnot(!anyDuplicated(forward_ela3_booklet$page), !is.unsorted(forward_ela3_booklet$location))
forward_ela3 <- d[1:6]

set.seed(20261223)
I <- 30; J <- 12; N <- 2000
angoff3_items <- data.frame(item = sprintf("item%02d", 1:I), a = round(rlnorm(I, 0, 0.25), 2),
                            b = round(rnorm(I, 0.1, 0.9), 2), c = 0)
P <- function(th) outer(angoff3_items$b, th, function(b, t) plogis(1.7 * angoff3_items$a * (t - b)))
sev <- rnorm(J, 0, 0.20)
angoff3 <- lapply(c(basic = -0.8, proficient = 0.2, advanced = 1.2), function(t0) {
  p <- P(t0 + sev + rnorm(J, 0, 0.12))
  m <- plogis(qlogis(p) + rnorm(I * J, 0, 0.45))
  m[] <- round(pmin(pmax(m, 0.01), 0.99), 2)
  dimnames(m) <- list(angoff3_items$item, sprintf("P%02d", 1:J)); m
})
th <- rnorm(N, 0.2, 1)
score <- colSums(matrix(rbinom(I * N, 1, P(th)), I))
lev <- c("Below", "Basic", "Proficient", "Advanced")
exam_scores <- data.frame(score = score, level = lev[findInterval(th + rnorm(N, 0, 0.35), c(-0.8, 0.2, 1.2)) + 1])
k <- read.csv("data-raw/kmle_ratings.csv")
kmle_yesno <- lapply(split(k, k$round), function(z) {
  m <- as.matrix(z[grep("^P[0-9]+$", names(z))]); rownames(m) <- z$item; storage.mode(m) <- "integer"; m
})
names(kmle_yesno) <- paste("Round", 1:5)
kmle_failure <- read.csv("data-raw/kmle_failure.csv")
kmle_hofstee <- read.csv("data-raw/kmle_hofstee.csv")
for (n in c("kmle_yesno", "kmle_failure", "kmle_hofstee", "forward_ela3", "forward_ela3_booklet", "angoff3", "angoff3_items", "exam_scores")) {
  save(list = n, file = file.path("data", paste0(n, ".rda")), compress = "xz", version = 2)
}
