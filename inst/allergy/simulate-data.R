# All values are invented. One row per participant, scheduled visit and measurement.
simulate_allergy <- function(study) {
  seed <- as.integer(study$seed)
  n <- as.integer(study$sample_size$planned)
  ids <- vapply(study$arms, function(a) a$id, "")
  sequences <- unlist(study$sequences)
  # Two withdrawals and three deviations leave at least two pairs in the PP set.
  stopifnot(length(n) == 1L, n >= 7L, length(seed) == 1L, !is.na(seed),
            identical(sort(unname(ids)), c("A", "B", "C")), length(sequences) > 0,
            all(vapply(strsplit(sequences, ""), function(x) identical(sort(x), sort(ids)), TRUE)))
  set.seed(seed)
  people <- data.frame(id = seq_len(n), sequence = sample(rep(sequences, length.out = n)),
                       age = sample(18:65, n, replace = TRUE), safety = TRUE, itt = TRUE)
  people$last <- ifelse(people$id > n - 2, 1L, 3L)
  people$fas <- people$last == 3
  people$deviation <- people$id %in% 1:3
  people$pp <- people$fas & !people$deviation

  planned <- data.frame(id = rep(people$id, each = 3), period = rep(1:3, n))
  planned$arm <- substring(people$sequence[planned$id], planned$period, planned$period)
  visits <- subset(planned, period <= people$last[id])
  visits$event <- runif(nrow(visits)) < 0.15
  visits$flow <- round(rnorm(nrow(visits), 300, 38))
  scores <- visits[rep(seq_len(nrow(visits)), each = 13), c("id", "period", "arm")]
  scores$minute <- rep(seq(0, 180, 15), nrow(visits))
  baseline <- rnorm(n, 1.6, 0.35)
  effect <- c(A = -0.65, B = -0.25, C = 0)
  mu <- baseline[scores$id] + effect[scores$arm] * (1 - exp(-scores$minute / 45))
  symptoms <- replicate(4, pmin(3, pmax(0, round(rnorm(nrow(scores), mu, 0.65)))))
  scores$tnss <- rowSums(symptoms)
  list(people = people, planned = planned, visits = visits, scores = scores)
}
