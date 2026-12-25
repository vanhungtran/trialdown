# Two descriptive views of the same simulated complete-period population.
# The profile compares means over time. The paired plot shows how individuals
# differ across treatments. The report uses the clinical teal colour mapping.
allergy_plots <- function(results, labels, colours, style = trialdown::theme_trial()) {
  order <- c("C", "B", "A")
  prepare <- function(x) {
    x$arm <- factor(x$arm, levels = order)
    x
  }
  style <- style + ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_blank())
  scale <- ggplot2::scale_colour_manual(values = colours, breaks = order, labels = unname(labels[order]))
  profile <- ggplot2::ggplot(prepare(results$profile),
      ggplot2::aes(minute, tnss, colour = arm, linetype = arm)) +
    ggplot2::geom_line(linewidth = 0.85) + scale +
    ggplot2::scale_linetype_manual(values = c(C = "dotted", B = "dashed", A = "solid"),
                                   breaks = order, labels = unname(labels[order])) +
    ggplot2::scale_x_continuous(breaks = seq(0, 180, 30)) +
    ggplot2::labs(x = "Time (minutes)", y = "Mean nasal symptom score", colour = NULL, linetype = NULL) +
    style
  paired <- ggplot2::ggplot(prepare(results$scores), ggplot2::aes(arm, tnss, group = id)) +
    ggplot2::geom_line(colour = "#84949D", alpha = 0.42, linewidth = 0.35) +
    ggplot2::geom_point(ggplot2::aes(colour = arm), size = 1.6, alpha = 0.75) + scale +
    ggplot2::scale_x_discrete(labels = labels, expand = ggplot2::expansion(add = 0.42)) +
    ggplot2::labs(x = NULL, y = "Participant mean score") +
    style + ggplot2::theme(legend.position = "none")
  list(profile = profile, paired = paired)
}
