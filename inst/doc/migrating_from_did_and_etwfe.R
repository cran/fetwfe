## ----setup, include = FALSE---------------------------------------------------
has_did <- requireNamespace("did", quietly = TRUE)
knitr::opts_chunk$set(
	collapse = TRUE,
	comment = "#>",
	eval = has_did
)

## ----did-data-----------------------------------------------------------------
library(did)
data(mpdta)
head(mpdta[, c("countyreal", "year", "first.treat", "lemp")])

## ----did-convert--------------------------------------------------------------
library(fetwfe)

fdf <- attgtToFetwfeDf(
	mpdta,
	yname = "lemp",
	tname = "year",
	idname = "countyreal",
	gname = "first.treat"
)

res <- fetwfe(
	pdata = fdf,
	time_var = "time_var",
	unit_var = "unit_var",
	treatment = "treatment",
	response = "response"
)

round(c(ATT = res$att_hat, SE = res$att_se), 4)

## ----etwfe-convert------------------------------------------------------------
edf <- etwfeToFetwfeDf(
	mpdta,
	yvar = "lemp",
	tvar = "year",
	idvar = "countyreal",
	gvar = "first.treat"
)

# Byte-identical to the fetwfe-ready panel from the did converter above:
identical(edf, fdf)

