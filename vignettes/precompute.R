# Rebuild the precomputed vignette and article (needs the network, and pizzarr with the
# numcodecs shuffle/zlib codecs: the mdsumner/pizzarr icechunk-handoff branch).
#
#   cd vignettes && Rscript precompute.R
knitr::knit("tabularberg.Rmd.orig", "tabularberg.Rmd")

# The article also needs pizzarr's IcechunkStore, and gdalraster built with
# GDAL >= 3.14. Knitted in its own directory, so its figures land beside it.
old <- setwd("articles")
knitr::knit("three-readers.Rmd.orig", "three-readers.Rmd")
setwd(old)
