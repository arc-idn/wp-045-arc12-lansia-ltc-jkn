# Show, under a figure the report embeds from a file, the folder code that draws it (PI 15 Oct). R twin of arc_figcode.py.
# In a chunk with `#| echo: false` and `#| results: asis`:   figure_code("A1_national_trends")
# Shows the code from just after the previous figure's save call down to this figure's save call.
# A figure no script in the folder draws stops the render.
# A figure the report prints from a ggplot object (no file stem in the call): name the object, figure_code("figure_1");
# it shows the statement that builds the object plus the earlier top-level objects that statement uses (theme, data).
# ponytail: top-level figure scripts only (save call per figure); a figure drawn inside a function shows its save block.

# last line of the top-level statement that starts at line j (brackets balanced, no trailing operator)
.fc_stmt_end <- function(L, j) {
  depth <- 0
  for (k in j:length(L)) {
    s <- gsub("#.*$", "", gsub("\"[^\"]*\"|'[^']*'|`[^`]*`", "", L[k]))
    depth <- depth + nchar(gsub("[^([{]", "", s)) - nchar(gsub("[^])}]", "", s))
    if (depth <= 0 && !grepl("(\\+|\\|>|%>%|,|<-|=|\\(|&|\\|)\\s*$", s)) return(k)
  }
  length(L)
}

.fc_object <- function(stem, files) {
  for (f in files) {
    L <- readLines(f, warn = FALSE)
    j <- grep(paste0("^", gsub(".", "\\.", stem, fixed = TRUE), "\\s*(<-|=)"), L)
    if (!length(j)) next
    j <- j[1]; e <- .fc_stmt_end(L, j)
    ids <- unique(regmatches(paste(L[j:e], collapse = " "), gregexpr("[A-Za-z_.][A-Za-z0-9_.]*", paste(L[j:e], collapse = " ")))[[1]])
    spans <- list()
    for (v in setdiff(ids, stem)) {
      d <- grep(paste0("^", gsub(".", "\\.", v, fixed = TRUE), "\\s*(<-|=)"), L[seq_len(j - 1)])
      if (length(d)) { d <- max(d); spans[[length(spans) + 1]] <- c(d, .fc_stmt_end(L, d)) }
    }
    spans[[length(spans) + 1]] <- c(j, e)
    spans <- spans[order(vapply(spans, `[`, 1, 1))]
    code <- paste(vapply(spans, function(s) paste(L[s[1]:s[2]], collapse = "\n"), ""), collapse = "\n\n")
    where <- paste(vapply(spans, function(s) if (s[1] == s[2]) as.character(s[1]) else paste(s[1], "to", s[2]), ""), collapse = ", ")
    return(list(f = f, where = where, code = gsub("\u2014|\u2013", "-", code)))
  }
  NULL
}

figure_code <- function(stem, dirs = "R") {
  stem <- sub("\\.(svg|png|pdf)$", "", basename(stem))
  files <- list.files(dirs, pattern = "\\.R$", full.names = TRUE, recursive = TRUE)
  files <- files[!grepl("_archive|/_arc/|arc_style\\.R$|arc_figcode\\.R$", files)]
  pat <- paste0("[\"'/]", gsub(".", "\\.", stem, fixed = TRUE), "(\\.(svg|png|pdf))?[\"']")
  for (f in files) {
    L <- readLines(f, warn = FALSE)
    hit <- grep(pat, L)
    hit <- hit[!grepl("^\\s*#", L[hit])]
    if (!length(hit)) next
    i <- hit[grepl("save|ggsave|svglite|write", L[hit])][1]
    if (is.na(i)) i <- hit[1]
    saves <- grep("^\\s*(save_fig|save_figure|ggsave|svglite)\\(", L)
    prev <- saves[saves < i]
    a <- if (length(prev)) max(prev) + 1 else {
      obj <- regmatches(L[i], regexec("\\(\\s*([A-Za-z_.][A-Za-z0-9_.]*)\\s*,", L[i]))[[1]][2]
      j <- if (!is.na(obj)) grep(paste0("^", obj, "\\s*(<-|=)"), L[seq_len(i)]) else integer(0)
      j <- if (length(j)) max(j) else i
      ids <- unique(regmatches(paste(L[j:i], collapse = " "), gregexpr("[A-Za-z_.][A-Za-z0-9_.]*", paste(L[j:i], collapse = " ")))[[1]])
      dep <- unlist(lapply(setdiff(ids, obj), function(v) grep(paste0("^", gsub(".", "\\.", v, fixed = TRUE), "\\s*(<-|=)"), L[seq_len(j)])))
      if (length(dep)) min(c(dep, j)) else j   # a figure assembled from panels shows the panels too (MS_Fig1)
    }
    while (a < i && !nzchar(trimws(L[a]))) a <- a + 1
    code <- gsub("\u2014|\u2013", "-", paste(L[a:i], collapse = "\n"))
    cat('<details class="code-fold figure-code"><summary>Code: how this figure is drawn (', f, ", lines ", a, " to ", i,
        ")</summary>\n\n```r\n", code, "\n```\n\n</details>\n\n", sep = "")
    return(invisible(TRUE))
  }
  ob <- .fc_object(stem, files)
  if (!is.null(ob)) {
    cat('<details class="code-fold figure-code"><summary>Code: how this figure is drawn (', ob$f, ", lines ", ob$where,
        ")</summary>\n\n```r\n", ob$code, "\n```\n\n</details>\n\n", sep = "")
    return(invisible(TRUE))
  }
  stop("no script in this folder draws the figure '", stem, "'")
}
