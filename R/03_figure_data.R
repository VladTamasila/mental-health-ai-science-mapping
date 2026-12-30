# 03 - Turn the results of 02 into the small data files read by the TikZ/pgfplots templates.
# Input : output/*.csv and figures/labels/*.csv (short labels and label positions, written by hand)
# Output: figures/data/*.dat (semicolon-separated)
dir.create("figures/data", showWarnings = FALSE, recursive = TRUE)
rd <- function(name) read.csv(file.path("output", paste0(name, ".csv")), check.names = FALSE,
                              stringsAsFactors = FALSE, encoding = "UTF-8")
lab <- function(name) read.csv(file.path("figures/labels", paste0(name, ".csv")), sep = ";", quote = "",
                               stringsAsFactors = FALSE, encoding = "UTF-8")
put <- function(x, name) {
  num <- vapply(x, is.numeric, TRUE)
  x[num] <- lapply(x[num], function(v) round(v, 4))
  write.table(x, file.path("figures/data", paste0(name, ".dat")), sep = ";", quote = FALSE,
              row.names = FALSE, fileEncoding = "UTF-8")
}

# -- bars and scatter -------------------------------------------------------
put(rd("years"), "years")
ct <- rd("countries"); ct <- ct[ct$documents >= 4, ]
l <- lab("countries")
ct$anchor <- l$anchor[match(ct$country, l$name)]
put(ct, "countries")

# -- thematic maps: the two axes cross at the mean rank, moved here to (0, 0) --
theme_map <- function(name) {
  d <- rd(name); l <- lab(name)
  words <- strsplit(d$name_full, "\n", fixed = TRUE)
  w <- function(k) vapply(words, function(v) if (length(v) >= k) v[k] else "", "")
  i <- match(d$name, l$name)
  stopifnot(!anyNA(i))
  put(data.frame(x = d$rcentrality - mean(d$rcentrality), y = d$rdensity - mean(d$rdensity),
                 freq = d$freq, cluster = l$colour[i], w1 = w(1), w2 = w(2), w3 = w(3)), name)
}
for (m in c("thematic_map", "thematic_map_period1", "thematic_map_period2")) theme_map(m)

# -- thematic evolution: a band per link, its width is the weighted inclusion index --
n <- rd("evolution_nodes"); e <- rd("evolution_edges"); l <- lab("evolution")
n$rank <- l$rank[match(paste(n$slice, n$name), paste(l$slice, l$name))]
n$colour <- l$colour[match(paste(n$slice, n$name), paste(l$slice, l$name))]
stopifnot(!anyNA(n$rank))
gap <- 0.22
n$top <- 0; n$bottom <- 0
for (s in 1:2) {
  y <- 0
  for (k in which(n$slice == s)[order(n$rank[n$slice == s])]) {
    h <- sum(e$Inc_Weighted[(if (s == 1) e$from else e$to) == n$id[k]])
    n$top[k] <- y; n$bottom[k] <- y - h; y <- y - h - gap
  }
}
r <- function(id) n$rank[match(id, n$id)]
e$a <- 0; e$b <- 0
for (k in n$id[n$slice == 1]) {
  y <- n$top[n$id == k]
  for (j in which(e$from == k)[order(r(e$to[e$from == k]))]) { e$a[j] <- y; y <- y - e$Inc_Weighted[j] }
}
for (k in n$id[n$slice == 2]) {
  y <- n$top[n$id == k]
  for (j in which(e$to == k)[order(r(e$from[e$to == k]))]) { e$b[j] <- y; y <- y - e$Inc_Weighted[j] }
}
put(data.frame(slice = n$slice, top = n$top, bottom = n$bottom, cluster = n$colour, label = n$name), "evolution_nodes")
put(data.frame(ltop = e$a, lbottom = e$a - e$Inc_Weighted, rtop = e$b, rbottom = e$b - e$Inc_Weighted,
               cluster = n$colour[match(e$from, n$id)], weight = e$Inc_Weighted), "evolution_bands")

# -- networks: layout, clusters and link weights computed by bibliometrix ---
network <- function(name) {
  v <- rd(paste0(name, "_nodes")); e <- rd(paste0(name, "_edges")); l <- lab(name)
  i <- match(trimws(v$name), l$name)
  stopifnot(!anyNA(i))
  e <- unique(e[, c("from", "to", "num")])
  a <- match(e$from, v$name); b <- match(e$to, v$name)
  put(data.frame(x1 = v$x[a], y1 = v$y[a], x2 = v$x[b], y2 = v$y[b], weight = e$num,
                 cluster = ifelse(v$community[a] == v$community[b], v$community[a], 0)), paste0(name, "_edges"))
  put(data.frame(x = v$x, y = v$y, size = v$size, cluster = v$community,
                 anchor = l$anchor[i], label = l$label[i]), paste0(name, "_nodes"))
}
for (m in c("cooccurrence", "cocitation", "coupling")) network(m)

# -- historiograph: one column per year, one block of rows per connected group --
e <- rd("historiograph_edges"); l <- lab("historiograph")
docs <- sort(unique(c(e$citing, e$cited)))
stopifnot(all(docs %in% l$name))
v <- l[match(docs, l$name), ]
put(data.frame(year = v$year, row = v$row, cluster = v$group, label = v$label), "historiograph_nodes")
a <- match(e$citing, v$name); b <- match(e$cited, v$name)
put(data.frame(yearA = v$year[a], rowA = v$row[a], yearB = v$year[b], rowB = v$row[b], cluster = v$group[a]),
    "historiograph_edges")
cat("Written:", length(list.files("figures/data")), "data files in figures/data/\n")
