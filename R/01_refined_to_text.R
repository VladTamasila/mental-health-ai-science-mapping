# 01 - Convert the curated CSV (exported from OpenRefine, Scopus column names)
#      into the Web of Science plain-text format read by bibliometrix.
# Input : data/corpus_118_refined.csv      Output: data/corpus_118.txt

refined <- read.csv("data/corpus_118_refined.csv", check.names = FALSE,
                    colClasses = "character", encoding = "UTF-8")
names(refined)[1] <- sub("^\ufeff", "", names(refined)[1])
refined[is.na(refined)] <- ""

squash <- function(x) trimws(gsub("[[:space:]]+", " ", x))
split_multi <- function(x) {
  v <- squash(strsplit(x, ";", fixed = TRUE)[[1]])
  v[nzchar(v)]
}
# keywords: a synonym merged in OpenRefine can repeat a term inside a document
keywords <- function(x) paste(unique(split_multi(x)), collapse = "; ")

# "de Arriba-Perez F.J." -> "de Arriba-Perez, FJ"
author <- function(a) {
  parts <- strsplit(a, " ", fixed = TRUE)[[1]]
  if (length(parts) < 2) return(a)
  k <- length(parts)
  paste0(paste(parts[-k], collapse = " "), ", ", gsub(".", "", parts[k], fixed = TRUE))
}

# In the Scopus CSV each reference ends with "(year)" and ";" also separates the
# authors inside it: cut after "(year);" and turn the remaining ";" into ",".
references <- function(x, source) {
  if (!nzchar(x)) return(character(0))
  if (source == "Scopus") {
    x <- gsub("(\\([0-9]{4}\\));[[:space:]]*", "\\1\n", x, perl = TRUE)
    v <- squash(gsub(";", ",", strsplit(x, "\n", fixed = TRUE)[[1]], fixed = TRUE))
  } else {
    v <- split_multi(x)
  }
  v[nzchar(v)]
}

# WoS layout: tag on the first line, continuation lines start with three spaces
tag <- function(name, value) {
  value <- squash(value)
  value <- value[nzchar(value)]
  if (length(value) == 0) return(character(0))
  c(paste(name, value[1]), if (length(value) > 1) paste0("   ", value[-1]))
}

record <- function(r) {
  g <- function(col) r[[col]]
  cited <- references(g("References"), g("Source"))
  # bibliometrix cuts affiliations at full stops, so the inner ones are removed
  aff <- gsub(".", "", split_multi(g("Affiliations")), fixed = TRUE)
  tc <- if (nzchar(g("Cited by"))) g("Cited by") else "0"
  c("PT J",
    tag("AU", vapply(split_multi(g("Authors")), author, "")),
    tag("TI", g("Title")),
    tag("SO", g("Source title")),
    tag("LA", g("Language of Original Document")),
    tag("DT", g("Document Type")),
    tag("DE", keywords(g("Author Keywords"))),
    tag("ID", keywords(g("Index Keywords"))),
    tag("AB", g("Abstract")),
    tag("C1", paste0(aff, ".")),
    tag("RP", g("Correspondence Address")),
    tag("CR", cited),
    tag("NR", as.character(length(cited))),
    tag("TC", tc),
    tag("PU", g("Publisher")),
    tag("J9", gsub(".", "", g("Abbreviated Source Title"), fixed = TRUE)),
    tag("JI", g("Abbreviated Source Title")),
    tag("PY", g("Year")),
    tag("VL", g("Volume")),
    tag("IS", g("Issue")),
    tag("BP", g("Page start")),
    tag("EP", g("Page end")),
    tag("DI", g("DOI")),
    tag("UT", g("EID")),
    "ER", "")
}

out <- c("FN Clarivate Analytics Web of Science", "VR 1.0",
         unlist(lapply(seq_len(nrow(refined)), function(i) record(as.list(refined[i, ])))),
         "EF")
con <- file("data/corpus_118.txt", open = "wb")
writeLines(enc2utf8(out), con, useBytes = TRUE)
close(con)
cat("Written:", nrow(refined), "documents ->  data/corpus_118.txt\n")
stopifnot(nrow(refined) == 118, sum(out == "ER") == 118)
