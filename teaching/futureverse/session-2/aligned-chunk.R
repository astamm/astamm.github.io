# aligned-chunk.R — knitr engine producing line-aligned code/console transcripts
# for the session-2 deck. Each source line shares a grid row with the output it
# produced, so code stays in its column and output lands on the matching line.

# ---- token class mapping: highr -> Quarto/pandoc classes (see styles_template) ----
tok_map <- c(
  kwd = "fu",  # function calls
  kwa = "cf",  # control-flow keywords
  def = "",    # plain identifiers -> no span
  kwb = "kw",  # keyword operators (<-)
  num = "dv",  # numbers
  sng = "st",  # strings
  com = "co",  # comments
  opt = "ot",  # operators
  kwc = "dt",  # constants in keyword position
  slc = "st",  # symbols
  ext = "fu",  # external function calls
  std = "fu",  # standard function calls
  eq  = "ot",  # equals
  pp  = "op"   # punctuation
)

# highlight one source line -> HTML with pandoc token classes
hl_line <- function(line) {
  if (!nzchar(trimws(line))) return("")
  html <- tryCatch(highr::hi_html(line), error = function(e) NULL)
  if (is.null(html)) return(htmltools::htmlEscape(line))
  for (nm in names(tok_map)) {
    pat <- paste0('class="hl ', nm, '"')
    rep <- tok_map[[nm]]
    if (nzchar(rep)) {
      html <- gsub(pat, paste0('class="', rep, '"'), html, fixed = TRUE)
    } else {
      html <- gsub(paste0('<span class="hl def">([^<]*)</span>'), "\\1", html)
    }
  }
  gsub('class="hl [a-z]+"', "", html)
}

# flatten evaluate() events into block list: each block = src lines + output lines
build_transcript <- function(events) {
  blocks <- list()
  cur_src <- NULL
  cur_out <- character()
  for (ev in events) {
    if (inherits(ev, "source")) {
      if (!is.null(cur_src)) blocks[[length(blocks) + 1L]] <- list(src = cur_src, out = cur_out)
      cur_src <- paste(ev, collapse = "\n")
      cur_out <- character()
    } else if (is.character(ev)) {
      cur_out <- c(cur_out, ev)
    } else if (inherits(ev, "message")) {
      cur_out <- c(cur_out, paste0("Message: ", sub("\n$", "", conditionMessage(ev))))
    } else if (inherits(ev, "warning")) {
      cur_out <- c(cur_out, paste0("Warning: ", sub("\n$", "", conditionMessage(ev))))
    } else if (inherits(ev, "error")) {
      cur_out <- c(cur_out, paste0("Error: ", sub("\n$", "", conditionMessage(ev))))
    }
  }
  if (!is.null(cur_src)) blocks[[length(blocks) + 1L]] <- list(src = cur_src, out = cur_out)
  blocks
}

# render one chunk's interleaved transcript as an HTML grid
render_aligned <- function(code) {
  events <- evaluate::evaluate(code, envir = knitr::knit_global(), stop_on_error = 0L)
  blocks <- build_transcript(events)
  rows <- character()
  for (b in blocks) {
    src_lines <- strsplit(b$src, "\n", fixed = TRUE)[[1]]
    out_txt <- paste(b$out, collapse = "\n")
    # R pads the vector-index marker to align it under wider indices, so a
    # multi-element print starts with a leading space (" [1]  2  4 ..." vs
    # "[1] 100"). The outputs share one flush-left column; strip that printer
    # pad so the visible "[1]" markers line up across lines on the slide.
    out_txt <- gsub("(?m)^ \\[([0-9]+)\\]", "[\\1]", out_txt, perl = TRUE)
    n <- max(length(src_lines), 1L)
    for (i in seq_len(n)) {
      s <- src_lines[i]
      # the whole output block rides on the statement's last source line so
      # multi-line console output stays one coherent cell (one grid row per
      # source line, not per output line)
      o <- if (i == n) out_txt else ""
      shtml <- if (nzchar(s)) hl_line(s) else ""
      ohtml <- if (nzchar(o)) htmltools::htmlEscape(o) else ""
      rows <- c(rows, sprintf(
        '<div class="al-row"><div class="al-src"><pre><code class="sourceCode r">%s</code></pre></div><div class="al-out"><pre>%s</pre></div></div>',
        shtml, ohtml
      ))
    }
  }
  knitr::asis_output(paste0('<div class="al-chunk">', paste(rows, collapse = "\n"), "</div>"))
}

# register the engine
knitr::knit_engines$set(aligned = function(options) {
  render_aligned(paste(options$code, collapse = "\n"))
})
