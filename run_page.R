# Test harness (tooling only): runs one page's R blocks in order in one session,
# records errors, and saves a PNG for every top-level visible ggplot.
args  <- commandArgs(TRUE)
page  <- args[1]
imgdir <- "/home/claude/rviz-site/img"
files <- sort(list.files(file.path("/tmp/blocks", page), full.names = TRUE))
suppressMessages({ library(data.table); library(ggplot2) })
options(warn = -1)
set.seed(42)

skip_pat <- "plot3d\\(|persp3d|rglwidget|plot_gg\\(|plot_3d\\(|animate\\(|anim_save|saveWidget|render_snapshot|scatterplot3d\\(|ggMarginal"
manifest <- list(); errors <- character()

for (f in files) {
  idx <- as.integer(sub("\\.R$", "", basename(f)))
  lines <- readLines(f)
  lines <- lines[!grepl("^\\s*(install\\.packages|remotes::install_github|devtools::install_github|update\\.packages)\\(", lines)]
  txt <- paste(lines, collapse = "\n")
  if (page == "animation" && grepl("animate\\(p,", txt) && !grepl("gap|anim_save|plot_ly", txt)) {
    fd <- sprintf("/tmp/frames/%s-%03d", page, idx); dir.create(fd, recursive = TRUE, showWarnings = FALSE)
    txt <- gsub("animate\\(p,[^\n]*\\)", sprintf('animate(p, nframes = 24, fps = 8, width = 480, height = 320, renderer = file_renderer("%s"))', fd), txt)
    library(gganimate)
  } else if (grepl(skip_pat, txt)) { errors <- c(errors, sprintf("SKIP  %s#%d (3D/animation/interactive runtime)", page, idx)); next }
  exprs <- tryCatch(parse(text = txt, keep.source = TRUE), error = function(e) e)
  if (inherits(exprs, "error")) { errors <- c(errors, sprintf("PARSE %s#%d: %s", page, idx, conditionMessage(exprs))); next }
  k <- 0
  for (i in seq_along(exprs)) {
    src <- paste(deparse(exprs[[i]], width.cutoff = 200), collapse = " ")
    res <- tryCatch(withVisible(eval(exprs[[i]], globalenv())), error = function(e) e)
    if (inherits(res, "error")) {
      errors <- c(errors, sprintf("ERROR %s#%d: %s  <<%s>>", page, idx, gsub("\n", " ", conditionMessage(res)), substr(src, 1, 70)))
      next
    }
    if (res$visible && inherits(res$value, c("ggplot", "ggmatrix", "patchwork"))) {
      k <- k + 1
      fn <- sprintf("%s-%03d-%d.png", page, idx, k)
      ok <- tryCatch({
        png(file.path(imgdir, fn), width = 640, height = 420, res = 96, type = "cairo")
        print(res$value); dev.off(); TRUE
      }, error = function(e) { try(dev.off(), silent = TRUE); conditionMessage(e) })
      if (!isTRUE(ok)) { errors <- c(errors, sprintf("RENDER %s#%d: %s  <<%s>>", page, idx, ok, substr(src, 1, 70))); unlink(file.path(imgdir, fn)); k <- k - 1; next }
      m <- regmatches(src, regexpr("(geom|stat|facet|coord|theme|scale|ggMarginal|ggpairs)_?[a-z0-9_]*", src))
      cap <- if (length(m)) m else substr(src, 1, 40)
      manifest[[length(manifest) + 1]] <- list(idx = idx, file = fn, caption = cap)
    }
  }
}
writeLines(jsonlite::toJSON(manifest, auto_unbox = TRUE), file.path("/tmp/manifest", paste0(page, ".json")))
writeLines(errors, file.path("/tmp/manifest", paste0(page, ".err")))
message(sprintf("%-18s images: %3d   problems: %d", page, length(manifest), length(errors)))
