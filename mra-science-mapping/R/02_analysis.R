# 02 - All bibliometric analyses, without biblioshiny (same settings as its interface).
# Input : data/corpus_118.txt     Output: output/*.csv (the data behind every figure)
suppressPackageStartupMessages(library(bibliometrix))
dir.create("output", showWarnings = FALSE)
SEED <- 1234
save_csv <- function(x, name) {
  x <- as.data.frame(x)
  x[] <- lapply(x, function(v) if (is.list(v)) vapply(v, paste, "", collapse = " ") else v)
  write.csv(x, file.path("output", paste0(name, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
}
# pass only the arguments that the installed bibliometrix version knows
call_known <- function(f, args) do.call(f, args[names(args) %in% names(formals(f))])
problems <- character(0)
step <- function(name, code) {
  cat("--", name, "... ")
  tryCatch({ force(code); cat("ok\n") }, error = function(e) {
    problems <<- c(problems, paste0(name, ": ", conditionMessage(e)))
    cat("ERROR:", conditionMessage(e), "\n")
  })
}
save_net <- function(net, name) {
  v <- igraph::as_data_frame(net$graph, what = "vertices")
  if (!is.null(net$layout)) { v$x <- net$layout[, 1]; v$y <- net$layout[, 2] }
  save_csv(v, paste0(name, "_nodes"))
  save_csv(igraph::as_data_frame(net$graph, what = "edges"), paste0(name, "_edges"))
  save_csv(net$cluster_res, paste0(name, "_clusters"))
}

M <- convert2df("data/corpus_118.txt", dbsource = "wos", format = "plaintext")
stopifnot(nrow(M) == 118)
# the 112 Scopus documents, for the analyses based on cited references
S <- M[!grepl("^WOS:", M$UT), ]
S$DB <- "SCOPUS"
stopifnot(nrow(S) == 112)

step("main information", {
  res <- biblioAnalysis(M, sep = ";")
  capture.output(sm <- summary(res, k = 20, pause = FALSE), file = "output/summary.txt")
  save_csv(sm$MainInformationDF, "main_information")
})
step("documents per year", {
  y <- as.data.frame(table(year = M$PY)); names(y)[2] <- "documents"
  save_csv(y, "years")
})
step("author keywords", {
  kw <- strsplit(tolower(ifelse(is.na(M$DE), "", M$DE)), ";", fixed = TRUE)
  long <- data.frame(year = rep(M$PY, lengths(kw)), keyword = trimws(unlist(kw)))
  long <- long[nzchar(long$keyword), ]
  f <- as.data.frame(table(keyword = long$keyword), stringsAsFactors = FALSE)
  save_csv(f[order(-f$Freq, f$keyword), ], "author_keywords")
  p <- long[grepl("privacy", long$keyword), ]
  save_csv(p[order(p$year), ], "privacy_keywords")
})
step("countries", {
  r <- read.csv("data/corpus_118_refined.csv", check.names = FALSE, colClasses = "character", encoding = "UTF-8")
  short <- c("United States" = "USA", "United Kingdom" = "UK", "Korea" = "South Korea", "Republic of Korea" = "South Korea")
  who <- lapply(strsplit(r$Affiliations, ";", fixed = TRUE), function(a) {
    ct <- trimws(sub("^.*,", "", trimws(a)))
    ct <- ifelse(ct %in% names(short), short[ct], ct)
    unique(ct[nzchar(ct) & ct != "SoftlyAI"])   # company name ending one affiliation
  })
  cit <- as.numeric(ifelse(nzchar(r[["Cited by"]]), r[["Cited by"]], "0"))
  d <- data.frame(country = unlist(who), cit = rep(cit, lengths(who)))
  a <- aggregate(cit ~ country, d, function(v) c(length(v), sum(v)))
  a <- data.frame(country = a$country, documents = a$cit[, 1], citations = a$cit[, 2])
  a$per_document <- round(a$citations / a$documents, 1)
  save_csv(a[order(-a$documents, a$country), ], "countries")
  pr <- unlist(lapply(who[lengths(who) > 1], function(v) combn(sort(v), 2, paste, collapse = " - ")))
  pr <- as.data.frame(table(pair = pr), stringsAsFactors = FALSE)
  save_csv(pr[order(-pr$Freq, pr$pair), ], "country_pairs")
  writeLines(paste("international documents:", sum(lengths(who) > 1), "of", length(who)), "output/international.txt")
})

net_args <- list(normalize = "association", type = "auto", size = 5, size.cex = TRUE, remove.multiple = FALSE,
                 label.cex = TRUE, label.n = 50, cluster = "louvain", remove.isolates = TRUE,
                 edges.min = 2, seed = SEED, verbose = FALSE)
plot_net <- function(m, ...) call_known(networkPlot, c(list(NetMatrix = m), modifyList(net_args, list(...))))
grDevices::pdf("output/check_plots.pdf", width = 10, height = 8)

step("co-occurrence network", {
  m <- biblioNetwork(M, analysis = "co-occurrences", network = "author_keywords", n = 50, sep = ";")
  save_net(plot_net(m, Title = "Co-occurrence"), "cooccurrence")
})
step("thematic map", {
  tm <- call_known(thematicMap, list(M = M, field = "DE", n = 250, minfreq = 5, n.labels = 3,
                                     cluster = "louvain", repel = FALSE, seed = SEED))
  save_csv(tm$clusters, "thematic_map"); save_csv(tm$words, "thematic_map_words"); print(tm$map)
})
step("thematic evolution", {
  te <- call_known(thematicEvolution, list(M = M, field = "DE", years = 2022, n = 250, minFreq = 5, n.labels = 3,
                                           cluster = "louvain", repel = FALSE, seed = SEED))
  save_csv(te$Nodes, "evolution_nodes"); save_csv(te$Edges, "evolution_edges"); save_csv(te$Data, "evolution_data")
  for (k in seq_along(te$TM)) {
    save_csv(te$TM[[k]]$clusters, paste0("thematic_map_period", k))
    save_csv(te$TM[[k]]$words, paste0("thematic_map_period", k, "_words")); print(te$TM[[k]]$map)
  }
})
# bibliometrix counts a link between two themes only for the theme of the more frequent
# keyword; here every link counts for both themes, to check the order of the centralities
step("centrality check", {
  both_ways <- function(D, words, part) {
    m <- as.matrix(biblioNetwork(D, analysis = "co-occurrences", network = "author_keywords", sep = ";"))
    g <- words$Cluster[match(tolower(rownames(m)), words$Words)]
    m <- m[!is.na(g), !is.na(g)]; g <- g[!is.na(g)]
    strength <- m / outer(diag(m), diag(m)) * outer(g, g, "!=")
    v <- tapply(rowSums(strength), g, sum)
    data.frame(part = part, theme = words$Cluster_Label[match(names(v), words$Cluster)], centrality_both_ways = as.numeric(v))
  }
  r <- rbind(both_ways(M, tm$words, "2020-2024"),
             both_ways(M[M$PY <= 2022, ], te$TM[[1]]$words, "2020-2022"),
             both_ways(M[M$PY > 2022, ], te$TM[[2]]$words, "2023-2024"))
  save_csv(r[order(r$part, r$centrality_both_ways), ], "centrality_check")
})
step("co-citation network (Scopus)", {
  m <- biblioNetwork(S, analysis = "co-citation", network = "references", n = 50, sep = ";")
  save_net(plot_net(m, Title = "Co-citation"), "cocitation")
})
step("historiograph (Scopus)", {
  h <- histNetwork(S, sep = ";", verbose = FALSE)
  save_csv(h$histData[order(-h$histData$LCS), c("Paper", "DOI", "Year", "LCS", "GCS")], "local_citations")
  n <- as.matrix(h$NetMatrix); w <- which(n > 0, arr.ind = TRUE)
  e <- data.frame(citing = rownames(n)[w[, 1]], cited = colnames(n)[w[, 2]])
  save_csv(e[e$citing != e$cited, ], "historiograph_edges")
})
step("bibliographic coupling (Scopus)", {
  m <- biblioNetwork(S, analysis = "coupling", network = "references", n = 50, sep = ";")
  save_net(plot_net(m, Title = "Coupling"), "coupling")
})
step("coupling strength of all pairs (Scopus, all references)", {
  m <- as.matrix(biblioNetwork(S, analysis = "coupling", network = "references", sep = ";", shortlabel = FALSE))
  w <- which(m > 0 & upper.tri(m), arr.ind = TRUE)
  p <- data.frame(document_1 = rownames(m)[w[, 1]], document_2 = colnames(m)[w[, 2]], shared_references = m[w])
  save_csv(p[order(-p$shared_references, p$document_1), ], "coupling_all_pairs")
})
grDevices::dev.off()
capture.output(sessionInfo(), file = "output/session_info.txt")
writeLines(if (length(problems)) problems else "none", "output/problems.txt")
cat("\nFiles in output/:", length(list.files("output")), " | problems:", length(problems), "\n")
