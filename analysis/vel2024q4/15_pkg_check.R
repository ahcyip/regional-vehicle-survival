pk <- c("plotly","gganimate","gifski","geofacet","networkD3","webshot2","leaflet","sf","tigris","RColorBrewer","patchwork","here","htmlwidgets","chromote")
print(setNames(vapply(pk, requireNamespace, logical(1), quietly = TRUE), pk))
cat(R.version.string, "\n"); cat("pandoc:", Sys.which("pandoc"), "| RSTUDIO_PANDOC:", Sys.getenv("RSTUDIO_PANDOC"), "\n")
cat("chrome:", tryCatch(chromote::find_chrome(), error = function(e) conditionMessage(e)), "\n")
