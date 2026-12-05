test_that("image and shape layers use separate treatment scales", {
  skip_if_not_installed("ggimage")
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))
  magick::image_write(magick::image_blank(12, 12, color = "black"), path)
  design <- edibble::takeout(edibble::menu_factorial(trt = c(2, 3, 2), r = 2, seed = 1))
  treatments <- c("trt1", "trt2", "trt3")

  for (images in list(rep(path, 3), c(path, NA, path), rep(NA, 3))) {
    plot <- ggplot2::autoplot(design, fill = treatments, image = images,
                             random_fills = FALSE)
    built <- ggplot2::ggplot_build(plot)
    scales <- lapply(built$plot$layers, function(layer) {
      aesthetic <- grep("^(fill|colour)", names(layer$mapping), value = TRUE)
      if (length(aesthetic)) built$plot$scales$get_scales(aesthetic)
    })
    scales <- Filter(Negate(is.null), scales)
    expect_length(scales, 3)

    expected <- lapply(treatments, function(name) levels(design[[name]]))
    expect_equal(unname(lapply(scales, function(scale) scale$get_limits())), expected)
  }
})
