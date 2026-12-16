# Alt-text audit for Carpentries lessons.
# - R chunks: parse code into statements, track ggplot objects assigned in
#   earlier chunks of the same file, and count a chunk as drawing a figure when
#   it prints a ggplot (inline, by name, print(), (p <- ...), patchwork,
#   grid.arrange/plot_grid/ggarrange), calls base graphics, or include_graphics().
# - Python chunks ({python} in .Rmd/.qmd): count a chunk as drawing a figure
#   when it calls matplotlib, pandas .plot, seaborn, plotnine, plotly express
#   or altair. Python in plain .md lessons is not run; its plots are static
#   images and are covered by the Markdown image check.
# - Markdown images: ![text](src){alt=...}, ![text][ref], <img ...>, outside
#   code fences, in .Rmd and in hand-written .md (not .md rendered from .Rmd).
# Status: alt = explicit alt text; caption_only = only fig.cap / image text
# (used as fallback, but not a description); decorative = alt=""; none.
library(stringr)

gg_re <- "\\bggplot\\(|\\bqplot\\("
gg_combine_re <- "\\b(grid\\.arrange|arrangeGrob|plot_grid|ggarrange|wrap_plots)\\("
base_re <- "(^|[^A-Za-z0-9_.])(plot|hist|boxplot|barplot|image|heatmap|pairs|matplot|pie|dotchart|stripchart|mosaicplot|curve|smoothScatter|coplot|biplot)\\("
img_re <- "include_graphics\\("
py_re <- paste0(
  "\\bplt\\.(plot|scatter|hist|bar|barh|boxplot|violinplot|imshow|pie|errorbar|",
  "fill_between|stem|step|subplots|figure|show)\\(|",
  "\\.plot(\\.[a-z]+)?\\(|\\.(hist|boxplot|imshow)\\(|",
  "\\bsns\\.([a-z]+plot|heatmap|clustermap)\\(|",
  "\\bggplot\\(|\\bpx\\.[a-z_]+\\(|\\balt\\.Chart\\("
)
name_re <- "[A-Za-z.][A-Za-z0-9._]*"
assign_re <- paste0("^\\s*(", name_re, ")\\s*(<-|=(?!=))")
paren_assign_re <- paste0("^\\s*\\(\\s*(", name_re, ")\\s*<-")

statements <- function(code) {
  out <- character()
  buf <- character()
  bal <- 0
  for (l in code) {
    s <- str_remove(l, "\\s+#[^\"']*$")
    if (!length(buf) && str_detect(s, "^\\s*$")) next
    buf <- c(buf, s)
    nostr <- str_remove_all(s, "\"[^\"]*\"|'[^']*'")
    bal <- bal + str_count(nostr, "[(\\[{]") - str_count(nostr, "[)\\]}]")
    if (bal <= 0 && !str_detect(s, "(\\+|%>%|\\|>|,|<-|=)\\s*$")) {
      out <- c(out, paste(buf, collapse = "\n"))
      buf <- character()
      bal <- 0
    }
  }
  if (length(buf)) out <- c(out, paste(buf, collapse = "\n"))
  out
}

uses_plot_obj <- function(st, objs) {
  if (!length(objs)) return(FALSE)
  alt <- paste(str_replace_all(objs, "\\.", "\\\\."), collapse = "|")
  str_detect(st, paste0("^\\s*(print\\(\\s*)?(", alt, ")\\s*(\\)\\s*)?($|\\+|/|\\|)"))
}

# Classify one chunk's statements; updates the set of ggplot object names.
classify_chunk <- function(code, objs) {
  kinds <- character()
  if (any(str_detect(code, img_re))) kinds <- c(kinds, "image")
  if (any(str_detect(code, base_re))) kinds <- c(kinds, "base")
  for (st in statements(code)) {
    name <- str_match(st, assign_re)[, 2]
    if (!is.na(name)) {
      objs <- track_plot(objs, name, str_remove(st, assign_re))
      next
    }
    # (p <- ggplot(...)) both assigns and prints.
    objs <- track_plot(objs, str_match(st, paren_assign_re)[, 2], st)
    kinds <- c(kinds, statement_kind(st, objs))
  }
  list(kinds = unique(kinds), objs = objs)
}

# objs plus name, when value builds a ggplot or extends a known ggplot object.
track_plot <- function(objs, name, value) {
  if (is.na(name)) return(objs)
  if (str_detect(value, gg_re) || uses_plot_obj(value, objs)) union(objs, name) else objs
}

# Figure kind one (non-assignment) statement draws, if any.
statement_kind <- function(st, objs) {
  if (str_detect(st, "^\\s*ggsave\\(")) return(character())
  if (str_detect(st, gg_re) || str_detect(st, gg_combine_re)) return("ggplot")
  if (uses_plot_obj(st, objs)) return("ggplot-obj")
  character()
}

audit_chunks <- function(path, lines) {
  starts <- grep("^\\s*```+\\s*\\{(r|python)([ ,}].*)?$", lines)
  global_alt <- any(str_detect(lines, "opts_chunk\\$set\\([^#]*fig\\.alt"))
  objs <- character()
  out <- list()
  for (s in starts) {
    ch <- read_chunk(lines, s)
    if (is.null(ch) || str_detect(ch$optstr, "eval\\s*[=:]\\s*(FALSE|false|F\\b)")) next
    res <- chunk_kinds(ch, objs)
    objs <- res$objs
    if (chunk_hidden(ch$optstr) || !length(res$kinds)) next
    out[[length(out) + 1]] <- data.frame(
      file = path, line = s, type = "chunk",
      what = paste0(coalesce_na(str_match(ch$header, "\\{(?:r|python)[ ,]*([^,}= ]+)\\s*[,}]")[, 2], "<unnamed>"),
                    " [", paste(res$kinds, collapse = "+"), "]"),
      status = chunk_status(ch, global_alt),
      alt_text = chunk_alt_text(ch$header, ch$optstr, ch$body)
    )
  }
  do.call(rbind, out)
}

# Header, body and options (header plus #| lines) of the chunk starting at
# line s; NULL when the chunk is never closed.
read_chunk <- function(lines, s) {
  e <- s + which(str_detect(lines[(s + 1):length(lines)], "^\\s*```+\\s*$"))[1]
  if (is.na(e)) return(NULL)
  # A header may run over several lines, e.g. a fig.alt string with a line break.
  h <- s
  while (h < e - 1 && !str_detect(lines[h], "\\}\\s*$")) h <- h + 1
  header <- paste(lines[s:h], collapse = "\n")
  body <- if (e - 1 > h) lines[(h + 1):(e - 1)] else character()
  list(header = header, body = body,
       optstr = paste(c(header, str_subset(body, "^\\s*#\\|")), collapse = " "))
}

# Figure kinds a chunk draws; updates the ggplot object names (R chunks only).
chunk_kinds <- function(ch, objs) {
  code <- str_subset(ch$body, "^\\s*#", negate = TRUE)
  if (!str_detect(ch$header, "\\{python")) return(classify_chunk(code, objs))
  list(kinds = if (any(str_detect(code, py_re))) "python" else character(), objs = objs)
}

chunk_hidden <- function(optstr) {
  str_detect(optstr, "include\\s*[=:]\\s*(FALSE|false)") ||
    str_detect(optstr, "fig[.-]show\\s*[=:]\\s*['\"]?hide")
}

chunk_status <- function(ch, global_alt) {
  if (global_alt || str_detect(ch$optstr, "fig[.-]alt")) return("alt")
  if (any(str_detect(ch$body, "labs\\(.*\\balt\\s*="))) return("alt")
  if (str_detect(ch$optstr, "fig[.-]cap")) return("caption_only")
  "none"
}

# Literal fig.alt / fig-alt text of a chunk; NA when it is an R expression,
# set globally or via labs(alt = ...). A chunk drawing several figures may give
# one text each, fig.alt = c("...", "..."): these are joined with " | ".
chunk_alt_text <- function(header, optstr, body) {
  txt <- header_alt(header)
  if (is.na(txt)) {
    q <- str_match(optstr, "fig[.-]alt\\s*[=:]\\s*(\"([^\"]*)\"|'([^']*)')")
    txt <- coalesce_na(q[, 3], q[, 4])
  }
  if (is.na(txt)) {
    y <- str_match(body, "^\\s*#\\|\\s*fig-alt:\\s*(\\S.*?)\\s*$")[, 2]
    y <- y[!is.na(y)]
    if (length(y) && !str_detect(y[1], "^!expr\\b")) txt <- str_remove_all(y[1], "^[\"']|[\"']$")
  }
  str_squish(txt)
}

# fig.alt in the chunk header, read with R's parser: kept when it is a string
# or a c() of strings.
header_alt <- function(header) {
  opts <- str_match(header, "(?s)\\{(?:r|python)[ ,]*(.*)\\}\\s*$")[, 2]
  if (is.na(opts) || !str_detect(opts, "fig\\.alt")) return(NA_character_)
  call <- tryCatch(str2lang(paste0("f(", opts, ")")), error = function(e) NULL)
  if (is.null(call)) return(NA_character_)
  x <- as.list(call)[-1][["fig.alt"]]
  if (is.call(x) && identical(x[[1]], as.name("c"))) x <- as.list(x)[-1]
  if (!length(x) || !all(vapply(x, is.character, logical(1)))) return(NA_character_)
  paste(unlist(x), collapse = " | ")
}

coalesce_na <- function(x, y) ifelse(is.na(x), y, x)

# Image status from its alt attribute (NA when absent) and its image text.
alt_status <- function(alt_val, caption = "") {
  if (is.na(alt_val)) return(if (nzchar(str_trim(caption))) "caption_only" else "none")
  if (nzchar(str_trim(alt_val))) "alt" else "decorative"
}

# Lines with code fences and inline code blanked out.
blank_code <- function(lines) {
  fence <- str_detect(lines, "^\\s*(```|~~~)")
  lines[fence | cumsum(fence) %% 2 == 1] <- ""
  str_remove_all(lines, "`[^`]*`")
}

audit_images <- function(path, lines) {
  text <- paste(blank_code(lines), collapse = "\n")
  line_of <- function(pos) str_count(str_sub(text, 1, pos), "\n") + 1
  out <- list()
  add <- function(pos, what, status, alt_text) {
    out[[length(out) + 1]] <<- data.frame(file = path, line = line_of(pos),
                                          type = "md-image", what = what, status = status,
                                          alt_text = alt_text)
  }
  # Image text may hold one level of brackets, e.g. ![x[0] code](src).
  md <- "!\\[((?:[^\\[\\]]|\\[[^\\]]*\\])*)\\](\\(([^)\\s]*)[^)]*\\)|\\[[^\\]]*\\])(\\{[^}]*\\})?"
  loc <- str_locate_all(text, md)[[1]]
  m <- str_match_all(text, md)[[1]]
  for (k in seq_len(nrow(m))) {
    attrs <- coalesce_na(m[k, 5], "")
    alt <- str_match(attrs, "alt\\s*=\\s*(\"([^\"]*)\"|'([^']*)')")
    alt_val <- coalesce_na(alt[, 3], alt[, 4])
    add(loc[k, 1], coalesce_na(m[k, 4], m[k, 3]), alt_status(alt_val, m[k, 2]), alt_val)
  }
  html <- "<img\\b[^>]*>"
  loc <- str_locate_all(text, html)[[1]]
  tags <- str_extract_all(text, html)[[1]]
  for (k in seq_along(tags)) {
    alt <- str_match(tags[k], "\\balt\\s*=\\s*(\"([^\"]*)\"|'([^']*)')")
    alt_val <- coalesce_na(alt[, 3], alt[, 4])
    add(loc[k, 1], coalesce_na(str_match(tags[k], "src\\s*=\\s*[\"']([^\"']*)")[, 2], tags[k]),
        alt_status(alt_val), alt_val)
  }
  do.call(rbind, out)
}

audit_file <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  rbind(if (str_detect(path, "(?i)\\.(rmd|qmd)$")) audit_chunks(path, lines),
        audit_images(path, lines))
}

src <- list.files(pattern = "\\.(Rmd|qmd)$", recursive = TRUE)
md <- list.files(pattern = "\\.md$", recursive = TRUE)
md <- md[str_detect(md, "(^|/)(episodes|learners|instructors)/|^([^/]+/)?index\\.md$")]
md <- md[!str_remove(md, "\\.md$") %in% str_remove(src, "\\.(Rmd|qmd)$")]
res <- do.call(rbind, lapply(c(src, md), audit_file))
# Run inside one lesson repo, or in a folder holding several lesson repos.
single_repo <- dir.exists(".git")
res$lesson <- if (single_repo) basename(getwd()) else str_split_i(res$file, "/", 1)
# A caption is not a description, so caption_only counts as missing.
res$missing <- res$status %in% c("none", "caption_only")
miss <- res[res$missing, c("lesson", "file", "line", "type", "what", "status")]
miss <- miss[order(miss$file, miss$line), ]
args <- commandArgs(TRUE)
out <- if (length(args)) args[1] else "alt-audit.csv"
write.csv(miss, out, row.names = FALSE)

# Figures that have alt text: its length in words (tokens holding a letter or
# digit, so " | " separators and loose symbols are not counted), and whether
# it holds a file name (e.g. "plot.png"), a sign it was filled in mechanically.
# alt_text is NA when the text is not a literal (global fig.alt,
# labs(alt = ...), expressions).
has_alt <- res[res$status == "alt", c("lesson", "file", "line", "type", "what", "alt_text")]
has_alt <- has_alt[order(has_alt$file, has_alt$line), ]
has_alt$alt_words <- ifelse(is.na(has_alt$alt_text), NA, str_count(has_alt$alt_text, "\\S*[[:alnum:]]\\S*"))
has_alt$has_file_ext <- str_detect(has_alt$alt_text,
  "(?i)\\.(png|jpe?g|gif|svg|webp|bmp|tiff?|pdf)\\b")
out_alt <- if (length(args) > 1) args[2] else str_replace(out, "(\\.csv)?$", "-text.csv")
write.csv(has_alt, out_alt, row.names = FALSE)

if (single_repo) {
  cat("\nFigures missing alt text:\n")
  cat(sprintf("%s:%d: %s %s (%s)\n", miss$file, miss$line, miss$type, miss$what, miss$status), sep = "")
}

cat("\nMissing alt text by lesson and type:\n")
agg <- aggregate(cbind(total = 1, missing = missing) ~ lesson + type, res, sum)
agg$pct_missing <- round(100 * agg$missing / agg$total)
print(agg[order(agg$lesson, agg$type), ], row.names = FALSE)
cat("\nTotal missing:", sum(res$missing), "of", nrow(res),
    "figures (incl.", sum(res$status == "caption_only"), "caption only)\n")
