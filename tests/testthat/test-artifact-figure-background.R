# Published figures have no canvas unless background = "keep".

figure_text <- function(object, background = NULL) {
  path <- framework:::.fw_artifact_figure(object, withr::local_tempdir(.local_envir = parent.frame()),
                                          "accepts", background = background)
  list(path = path, text = paste(readLines(path, warn = FALSE), collapse = "\n"))
}

white_fills <- function(text) lengths(regmatches(text, gregexpr("fill: #FFFFFF", text, fixed = TRUE)))

# The alpha of a PNG's top-left pixel, read with base R. Every PNG row filter
# leaves the first pixel of the first row as stored.
png_corner_alpha <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  at <- 9L
  header <- NULL
  data <- raw()
  while (at < length(bytes)) {
    size <- sum(as.integer(bytes[at:(at + 3L)]) * 256^(3:0))
    type <- rawToChar(bytes[(at + 4L):(at + 7L)])
    body <- if (size) bytes[(at + 8L):(at + 7L + size)] else raw()
    if (type == "IHDR") header <- body
    if (type == "IDAT") data <- c(data, body)
    at <- at + 12L + size
  }
  colour_type <- as.integer(header[10])
  if (as.integer(header[9]) != 8L || !colour_type %in% c(2L, 6L)) skip("not an 8-bit RGB or RGBA PNG")
  if (colour_type == 2L) return(255L)
  as.integer(memDecompress(data, "gzip")[5])
}

test_that("a ggplot loses its white canvas and keeps its panel", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("svglite")
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  figure <- figure_text(plot)
  expect_match(figure$text, "<rect width='100%' height='100%' style='stroke: none; fill: none;'/>", fixed = TRUE)
  expect_identical(white_fills(figure$text), 0L)
  # theme_grey()'s grey panel stays
  expect_match(figure$text, "fill: #EBEBEB", fixed = TRUE)
  bw <- figure_text(plot + ggplot2::theme_bw())
  expect_identical(white_fills(bw$text), 1L) # the panel, not the canvas
})

test_that("background = 'keep' saves the figure on white, as before", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("svglite")
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  kept <- figure_text(plot, "keep")
  expect_match(kept$text, "fill: #FFFFFF;'/>", fixed = TRUE)
  expect_gt(white_fills(kept$text), 1L)
  withr::local_options(framework.figure_background = "keep")
  expect_gt(white_fills(figure_text(plot)$text), 1L)
})

test_that("a non-white plot.background is the author's and stays", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("svglite")
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "grey20"))
  expect_match(figure_text(plot)$text, "fill: #333333", fixed = TRUE)
})

test_that("patchwork, lattice, and base plots have no white canvas", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  skip_if_not_installed("lattice")
  skip_if_not_installed("svglite")
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  composed <- patchwork::wrap_plots(plot, plot) + patchwork::plot_annotation(title = "Two")
  expect_identical(white_fills(figure_text(composed)$text), 0L)
  expect_identical(white_fills(figure_text(lattice::xyplot(mpg ~ wt, mtcars))$text), 0L)
  grDevices::pdf(NULL)
  grDevices::dev.control("enable")
  graphics::plot(mtcars$wt, mtcars$mpg)
  recorded <- grDevices::recordPlot()
  grDevices::dev.off()
  expect_identical(white_fills(figure_text(recorded)$text), 0L)
})

test_that("the PNG fallback is transparent unless kept", {
  skip_if_not_installed("ggplot2")
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  testthat::local_mocked_bindings(.fw_artifact_svg_limit = function() 10)
  transparent <- figure_text(plot)$path
  expect_identical(basename(transparent), "figure.png")
  expect_identical(png_corner_alpha(transparent), 0L)
  expect_identical(png_corner_alpha(figure_text(plot, "keep")$path), 255L)
})

test_that("the plot description is the same either way", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("svglite")
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  description <- function(background) {
    directory <- withr::local_tempdir(.local_envir = parent.frame())
    framework:::.fw_artifact_figure(plot, directory, "accepts", background = background)
    path <- file.path(directory, "figure.phiz.json")
    if (file.exists(path)) readLines(path, warn = FALSE) else NULL
  }
  transparent <- description("transparent")
  expect_false(is.null(transparent))
  expect_identical(transparent, description("keep"))
})

test_that("background accepts only transparent or keep", {
  expect_error(framework:::.fw_figure_background("white"), "transparent")
  expect_error(publish(mtcars, background = "none"), "transparent")
  expect_identical(framework:::.fw_figure_background(), "transparent")
})
