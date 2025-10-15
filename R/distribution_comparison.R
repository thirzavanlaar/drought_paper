
dgumbel <- function(x, a, b) 1/b * exp((a-x)/b) * exp(-exp((a-x)/b))
pgumbel <- function(q, a, b) exp(-exp((a-q)/b))
qgumbel <- function(p, a, b) a-b*log(-log(p))

plot_comparison <- function(dataset, filename) {
  
  png(filename=filename)
  par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
  fw <- fitdist(dataset, "weibull")
  fg <- fitdist(dataset, "gamma")
  fln <- fitdist(dataset, "lnorm")
  fgev <- fitdist(dataset, "gumbel", start=list(a=10, b=10))
  plot.legend <- c("Weibull", "lognormal", "gamma", 'gumbel')
  denscomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
  qqcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
  cdfcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
  ppcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
  dev.off()

}

# TODO: find a way to save the output of gofstat as a table/data frame.
