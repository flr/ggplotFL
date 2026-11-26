# plot.R method schematic

Line numbers refer to `R/plot.R`.

Direct `ggplot()` methods: 10 originally (plus a dead duplicate `FLStocks,missing`, since removed). Now 6 methods plus the `plotListFLQuants` helper.

## Direct `ggplot()` calls

| Method | Line | Arguments |
|---|---|---|
| FLQuants,missing | 138 | probs, na.rm, worms, iter, single |
| FLQuantPoint,missing | 378 | mean, median |
| FLPar,missing | 487 | names |
| FLSR,missing | 723 | |
| FLSRs | 804 | legend_label, facets |
| FLIndices,missing | 944 | mean |
| plotListFLQuants (helper) | 980 | probs, alpha, worm, fages, na.rm |

## Relays (no direct `ggplot()`)

| Method | Line | Delegates to |
|---|---|---|
| FLQuant,missing | 75 | FLQuants,missing (L79) |
| FLQuant,FLQuant | 112 | FLQuants,missing with `single=TRUE` (L123) |
| FLQuantPoint,FLQuant | 426 | FLQuantPoint,missing or FLQuantPoint,FLQuants (L429, L431) |
| FLQuantPoint,FLQuants | 445 | FLQuantPoint,missing + geom_flquantiles (L449) |
| FLQuants,FLPar | 289 | FLQuants,missing + geom_hline (L292) |
| FLQuants,FLPars | 322 | FLQuants,missing + hline/text (L325) |
| FLStock,missing | 518 | metrics → FLQuants,missing (L559) |
| FLStock,FLStock | 581 | FLStocks,missing (L591) |
| FLStock,FLPar | 607 | FLQuants,FLPar (L610) |
| FLStock,FLQuants | 620 | plotListFLQuants (L633) |
| FLStock,FLStocks | 705 | FLStocks,missing (L708) |
| FLStocks,missing | 655 | plotListFLQuants (L665) |
| FLStocks,FLPar | 677 | plotListFLQuants (L696) |
| FLBiol,missing | 863 | FLQuants,missing (L868) |
| FLBiols,missing | 883 | plotListFLQuants (L888) |
| FLIndexBiomass,missing | 897 | FLQuants,missing (L902) + geom_smooth |
| FLIndex,missing | 920 | FLQuants,missing (L928) + ylab |

## Defaults

| Default | Lines |
|---|---|
| probs = c(0.05, 0.25, 0.50, 0.75, 0.95) | 76, 113, 139, 583, 659, 980 |
| metrics = Rec/SSB/Catch/F (FLStock methods) | 519, 582, 608, 621 |
| metrics = Rec/SB/C/F with unitSums (FLStocks,missing) | 656 |
| metrics = fn(x, y) SSB/F/Catch (FLStocks,FLPar) | 679 |
| metrics = Rec/B | 864, 884 |
