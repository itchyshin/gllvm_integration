# Fixed covariance fixture for fresh pair export and its reader safeguards.
source("tutorial/downloads/dogs-main-ten/fit-helpers.R")
key <- read.csv("tutorial/downloads/figure-gallery/data/dogs-figure4-trait-key.csv")
traits <- key$trait
b <- diag(length(traits))
w <- diag(length(traits))
b[1, 7] <- b[7, 1] <- 0.28
w[1, 7] <- w[7, 1] <- 0.09
dimnames(b) <- dimnames(w) <- list(traits, traits)
# Independently reorder the W rows and columns to exercise lookup by name.
m <- list(B_total = b, W_total = w[rev(traits), traits])
export <- dog_fresh_pair_rows(m, "glmmTMB", traits, key, "dogs-fixture")
stopifnot(nrow(export) == 45, all(export$trait1 != export$trait2))
d <- tempfile("dog-pairs-")
dir.create(d)
pair_path <- file.path(d, "dogs-main-ten-fresh-pairs.csv")
checks_path <- file.path(d, "dogs-main-ten-fit-checks.csv")
pass <- data.frame(engine = "glmmTMB", fit = "gllvmTMB-mapped start",
                   passes_teaching_screen = TRUE, fresh_pair_run = "dogs-fixture")
write <- function(x, path) write.csv(x, path, row.names = FALSE)
write(export, pair_path)
write(pass, checks_path)
p <- key$trait_label[c(1, 7)]
read <- function(pair = p) read_dog_fresh_pair(pair, directory = d)
result <- read()
stopifnot(identical(result, read(rev(p))), result$between == .28, result$within == .09,
          isTRUE(all.equal(result$between_minus_within, .19)))

reject <- function(expr, message) {
  actual <- tryCatch({force(expr); ""}, error = conditionMessage)
  stopifnot(grepl(message, actual, fixed = TRUE))
}
reject(read(c(p[1], p[1])), "two distinct trait labels")
reject(read(c(p[1], "Missing trait")), "two distinct trait labels")
write(transform(pass, passes_teaching_screen = FALSE), checks_path)
reject(read(), "did not pass its numerical screen")
write(rbind(pass, pass), checks_path)
reject(read(), "did not pass its numerical screen")
write(transform(pass, fresh_pair_run = "dogs-new-fit"), checks_path)
reject(read(), "same completed fit")
write(data.frame(status = "pending"), pair_path)
reject(read(), "Run the Dogs fit script")
cat("DOG_FRESH_PAIR_CHECKS_PASS\n")
