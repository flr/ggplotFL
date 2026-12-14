# Renders an example of every plot() method and plotting function.
# Set GGPLOTFL_GALLERY to a file path to keep the PDF for visual inspection.

test_that("every plot method and function has an example and renders", {

  data(ple4)
  data(ple4sex)
  data(nsher)
  data(ple4.index)
  data(ple4.indices)
  set.seed(1234)

  ca <- catch(ple4)
  fqs <- metrics(ple4, list(SSB=ssb, F=fbar))
  fqp <- FLQuantPoint(rlnorm(100, log(ca), 0.2))
  runs <- FLStocks(runA=ple4, runB=qapply(ple4, function(x) x * 1.1))
  ple4b <- qapply(ple4, function(x) x * 1.1)
  rps <- FLPar(F=0.14, SSB=1.8e5)

  # refit, so the SR plots have fitted values
  sr <- nsher
  model(sr) <- "bevholt"
  invisible(capture.output(sr <- suppressWarnings(fmle(sr))))

  bio <- as(ple4, "FLBiol")

  # length samples
  les <- lenSamples(catch.n(ple4)[, 1:10],
    invALK(FLPar(linf=42, k=2.1, t0=0.1), age=1:10))
  units(les) <- "cm"

  # retrospective runs: full, then one and two years removed
  maxy <- dims(ple4)$maxyear
  retros <- FLStocks(lapply(0:2, function(i) window(ple4, end=maxy - i)))
  names(retros) <- maxy - 0:2

  # hindcast runs: simulated by adding noise to the observed index
  idx <- ple4.indices[1]
  last <- dims(idx[[1]])$maxyear
  hind <- lapply(0:3, function(i) {
    z <- idx[[1]]
    index(z) <- rlnorm(1, 0, 0.1) * index(z)
    FLIndices(setNames(list(z), names(idx)))
  })
  names(hind) <- last - 0:3

  # names must match the signatures and functions found below;
  # text in [] marks extra variants of the same one
  cases <- list(
    "plot: FLQuant#missing" = function() plot(rnorm(100, ca, ca / 5)),
    "plot: FLQuant#FLQuant" = function() plot(ca, ca * 3),
    "plot: FLQuants#missing" = function() plot(fqs),
    "plot: FLQuants#FLPar" = function() plot(fqs, rps),
    "plot: FLQuants#FLPars" = function() plot(fqs, FLPars(
      F=FLPar(Fmsy=0.14, Fpa=0.35), SSB=FLPar(SBmsy=1.8e5, SBlim=1.1e5))),
    "plot: FLQuantPoint#missing" = function() plot(fqp),
    "plot: FLQuantPoint#FLQuant" = function() plot(fqp, ca),
    "plot: FLQuantPoint#FLQuants" = function() plot(fqp,
      divide(rlnorm(3, log(ca), 0.2))),
    "plot: FLPar#missing" = function() plot(FLPar(a=rnorm(200, 0.6, 0.2),
      b=rlnorm(200, 0.8, 0.3))),
    "plot: FLStock#missing" = function() plot(ple4sex),
    "plot: FLStock#FLStock" = function() plot(ple4, ple4b),
    "plot: FLStock#FLPar" = function() plot(ple4, rps),
    "plot: FLStock#FLQuants" = function() plot(ple4,
      FLQuants(SSB=ssb(ple4) * 1.2)),
    "plot: FLStocks#missing" = function() plot(runs),
    "plot: FLStocks#FLPar" = function() plot(runs,
      FLPar(FMSY=0.2, SBMSY=5e5),
      metrics=function(x, y) FLQuants(SSB=ssb(x) / c(y["SBMSY"]),
        F=fbar(x) / c(y["FMSY"]))),
    "plot: FLStock#FLStocks" = function() plot(ple4, runs),
    "plot: FLSR#missing" = function() plot(sr),
    "plot: FLSRs#ANY" = function() plot(FLSRs(bevholt=sr)),
    "plot: FLBiol#missing" = function() plot(bio),
    "plot: FLBiols#missing" = function() plot(FLBiols(a=bio, b=bio)),
    "plot: FLIndexBiomass#missing" = function() plot(
      FLIndexBiomass(index=ssb(ple4))),
    "plot: FLIndex#missing" = function() plot(ple4.index),
    "plot: FLIndices#missing" = function() plot(ple4.indices),

    "cohcorrplot: FLQuant" = function() cohcorrplot(catch.n(ple4)),
    "cohcorrplot: FLCohort" = function() cohcorrplot(FLCohort(stock.n(ple4))),
    "plotRunstest: FLQuants#missing" = function() plotRunstest(
      FLQuants(a=residuals(sr), b=residuals(sr) * -1)),
    "plotRunstest: FLQuants#FLQuants" = function() plotRunstest(
      FLQuants(a=fitted(sr)), FLQuants(a=rec(sr))),
    "plotRunstest: FLQuant#FLQuant" = function() plotRunstest(fitted(sr),
      rec(sr)),
    "plotLengths: FLQuant" = function() plotLengths(les),
    "plotLengths: FLQuant [vertical, decade]" = function() plotLengths(les,
      direction="vertical", block="decade"),
    "plotListFLQuants" = function() plotListFLQuants(list(
      a=fqs, b=metrics(ple4b, list(SSB=ssb, F=fbar)))),
    "plotRatios" = function() {
      x <- catch.n(ple4)[, ac(2008:2017)]
      plotRatios(x %/% yearMeans(x))
    },
    "plotRetros" = function() plotRetros(ple4, retros,
      rho=c(0.10, -0.05, 0.02)),
    "plotKobe" = function() plotKobe(ple4,
      refpts=FLPar(FMSY=0.28, SBMSY=555000)),
    "phasePlot" = function() phasePlot(data.frame(X=c(0.5, 1.2),
      Y=c(0.8, 1.5)), ggplot2::aes(x=X, y=Y)) + ggplot2::geom_path(),
    "plotXval" = function() plotXval(idx, hind)
  )

  # fails when a method or plotting function is added without an example
  ns <- asNamespace("ggplotFL")
  generics <- c("plot", "cohcorrplot", "plotRunstest", "plotLengths")
  methods_found <- unlist(lapply(generics, function(g)
    paste0(g, ": ", names(methods::findMethods(g, where=ns)))))
  funs <- grep("[Pp]lot", ls(ns), value=TRUE)
  funs <- setdiff(funs[!grepl("^ggplot", funs)], generics)
  expect_setequal(unique(sub(" \\[.*", "", names(cases))),
    c(methods_found, funs))

  out <- Sys.getenv("GGPLOTFL_GALLERY")
  if (!nzchar(out)) {
    out <- tempfile(fileext=".pdf")
  }

  pdf(out, width=10, height=7, onefile=TRUE)
  on.exit(dev.off())

  for (sig in names(cases)) {
    # print() is what actually builds and draws a ggplot
    expect_error(print(cases[[sig]]() + ggplot2::ggtitle(sig)), NA,
      label=sig)
  }

  invisible(out)
})
