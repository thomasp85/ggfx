test_that("with_custom works with theme_void() and magick filters (#29)", {
  implode <- function(x, factor = 0.5) {
    vp <- magick::image_read(get_viewport_area(x))
    vp <- magick::image_implode(vp, factor = factor)
    set_viewport_area(x, as.raster(vp, native = TRUE))
  }

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(x = factor(gear), y = disp)) +
    with_custom(
      ggplot2::geom_boxplot(ggplot2::aes(fill = factor(gear))),
      filter = implode
    ) +
    ggplot2::theme_void()

  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf), add = TRUE)
  ragg::agg_png(tf, width = 480, height = 480, res = 72)
  expect_error(print(p), NA)
  grDevices::dev.off()
  expect_true(file.exists(tf))

  p_no_legend <- p + ggplot2::theme(legend.position = "none")
  tf2 <- tempfile(fileext = ".png")
  on.exit(unlink(tf2), add = TRUE)
  grDevices::png(tf2)
  expect_error(print(p_no_legend), NA)
  grDevices::dev.off()
  expect_true(file.exists(tf2))
})

test_that("get_viewport_area and set_viewport_area align with panel pixels", {
  for (th in list(ggplot2::theme_void(), ggplot2::theme_minimal())) {
    checked <- FALSE
    inspect_filter <- function(x) {
      vp <- get_viewport_area(x)
      expect_false(any(vp == 0L))
      expect_identical(set_viewport_area(x, vp), x)
      checked <<- TRUE
      x
    }
    p <- ggplot2::ggplot() +
      with_custom(
        ggplot2::geom_rect(
          ggplot2::aes(xmin = 0, xmax = 1, ymin = 0, ymax = 1),
          fill = "red"
        ),
        filter = inspect_filter
      ) +
      ggplot2::scale_x_continuous(expand = c(0, 0)) +
      ggplot2::scale_y_continuous(expand = c(0, 0)) +
      th

    tf <- tempfile(fileext = ".png")
    ragg::agg_png(tf, width = 200, height = 200, res = 72)
    print(p)
    grDevices::dev.off()
    unlink(tf)
    expect_true(checked)
  }
})

test_that("get_raster_area and set_raster_area handle 0-based and clipped bounds", {
  r <- matrix(seq_len(20L), nrow = 4L, ncol = 5L)
  class(r) <- "nativeRaster"

  full <- get_raster_area(r, 0, 0, 5, 4)
  expect_identical(dim(full), c(4L, 5L))
  expect_identical(full, r)

  sub <- get_raster_area(r, 1, 1, 4, 3)
  expect_identical(dim(sub), c(2L, 3L))
  sub[] <- 99L
  updated <- set_raster_area(r, sub, 1, 1)
  expect_identical(dim(updated), c(4L, 5L))
  expect_identical(class(updated), "nativeRaster")
  expect_identical(as.integer(get_raster_area(updated, 1, 1, 4, 3)), rep(99L, 6L))

  clipped <- get_raster_area(r, -2, -1, 10, 10)
  expect_identical(clipped, r)

  over <- matrix(42L, nrow = 6L, ncol = 7L)
  class(over) <- "nativeRaster"
  updated_over <- set_raster_area(r, over, -1, -1)
  expect_identical(dim(updated_over), c(4L, 5L))
  expect_identical(as.integer(updated_over), rep(42L, 20L))

  empty <- get_raster_area(r, 2, 2, 2, 2)
  expect_identical(dim(empty), c(0L, 0L))
  expect_identical(set_raster_area(r, empty, 2, 2), r)
})
