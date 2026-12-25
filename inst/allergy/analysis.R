analyse_allergy <- function(data, labels) {
  p <- data$people
  v <- data$visits
  measurements <- data$scores
  keys <- c("id", "period", "arm")
  stopifnot(!anyDuplicated(p$id), !anyDuplicated(v[c("id", "arm")]),
            !anyDuplicated(v[c("id", "period")]), all(v$id %in% p$id),
            all(v$arm %in% names(labels)), !anyDuplicated(labels),
            !anyDuplicated(measurements[c("id", "period", "minute")]),
            all(measurements$minute %in% seq(0, 180, 15)),
            all(measurements$tnss %in% 0:12),
            nrow(measurements) == 13 * nrow(v),
            nrow(merge(measurements, v[keys], by = keys)) == nrow(measurements))
  per_visit <- aggregate(tnss ~ id + arm, data$scores, mean)
  sets <- list(ITT = p$id[p$itt], FAS = p$id[p$fas], PP = p$id[p$pp])
  disposition <- data.frame(Population = c("Randomised (ITT)", "Safety", "Completed all periods (FAS)",
                                           "Per protocol (PP)", "Withdrew after period 1"),
                            Participants = c(sum(p$itt), sum(p$safety), sum(p$fas), sum(p$pp), sum(p$last == 1)))
  pairs <- function(population, arm) {
    x <- subset(per_visit, id %in% sets[[population]])
    a <- x[x$arm == "C", c("id", "tnss")]
    b <- x[x$arm == arm, c("id", "tnss")]
    both <- merge(a, b, by = "id")
    delta <- both$tnss.x - both$tnss.y
    stopifnot(length(delta) >= 2)
    half <- qt(.975, length(delta) - 1) * sd(delta) / sqrt(length(delta))
    data.frame(Set = population, Spray = unname(labels[arm]), Pairs = length(delta),
               estimate = mean(delta), lower = mean(delta) - half, upper = mean(delta) + half)
  }
  contrasts <- do.call(rbind, lapply(names(sets), function(s) rbind(pairs(s, "A"), pairs(s, "B"))))
  exposure <- do.call(rbind, lapply(names(labels), function(id) {
    x <- v[v$arm == id & v$id %in% p$id[p$safety], ]
    data.frame(Treatment = unname(labels[id]), Exposed = nrow(x), Events = sum(x$event),
               Percent = sprintf("%.1f", 100 * mean(x$event)), Flow = sprintf("%.1f", mean(x$flow)))
  }))
  scores <- subset(data$scores, id %in% sets$FAS)
  profile <- aggregate(tnss ~ minute + arm, scores, mean)
  list(disposition = disposition, contrasts = contrasts, exposure = exposure, profile = profile,
       scores = subset(per_visit, id %in% sets$FAS))
}
