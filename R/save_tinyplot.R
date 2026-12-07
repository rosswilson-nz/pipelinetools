#' Save plot to SVG/PDF/PNG file
#'
#' Save plots to SVG/PDF/PNG file for inclusion in Typst source documents.
#'
#' Returns the path to the produced file(s).
#'
#' @param fn Plot-generating function
#' @param filename File name to create on disk
#' @param device (optional) Device to use for SVG output
#' @param device_pdf (optional) Device to use for PDF output
#' @param device_png (optional) Device to use for PNG output
#' @param height,width Plot size in inches (by default; use `units = ` to
#'     alternatively specify `"cm"`, `"mm`", or `"px"`).
#' @param web_fonts Passed through to `svglite::svglite()`.
#' @param ... Passed through to graphics devices.
#' @param pdf Whether to produce PDF output (as well as SVG).
#' @param png Whether to produce PNG output (as well as SVG).
#' @param create_dir Whether to create the output directory if it doesn't exist.
#'
#' @export
save_tinyplot <- function(
  fn,
  filename,
  device = NULL,
  device_pdf = NULL,
  device_png = NULL,
  height = NULL,
  width = NULL,
  web_fonts = list(),
  ...,
  pdf = TRUE,
  png = TRUE,
  create_dir = TRUE
) {
  height <- height %||% 8
  width <- width %||% 10
  if (create_dir) {
    fs::dir_create(fs::path("output", "_figures"))
  }

  file_svg <- fs::path("output", "_figures", filename, ext = "svg")
  out <- list(svg = file_svg)
  if (is.null(device)) {
    if (rlang::is_installed("svglite")) {
      svglite::svglite(
        file_svg,
        width = width,
        height = height,
        web_fonts = web_fonts,
        ...
      )
    } else {
      grDevices::svg(file_svg, width = width, height = height, ...)
    }
  } else {
    device(file_svg, width = width, height = height, ...)
  }
  fn()
  dev.off()

  if (pdf) {
    file_pdf <- fs::path("output", "_figures", filename, ext = "pdf")
    out <- append(out, list(pdf = file_pdf))
    if (is.null(device_pdf)) {
      if (rlang::is_installed("portable")) {
        device_pdf <- portable::portable_pdf
      } else {
        device_pdf <- grDevices::cairo_pdf
      }
    }
    device_pdf(file_pdf, width = width, height = height, ...)
    fn()
    dev.off()
  }

  if (png) {
    file_png <- fs::path("output", "_figures", filename, ext = "png")
    out <- append(out, list(png = file_png))
    if (is.null(device_png)) {
      if (rlang::is_installed("ragg")) {
        device_png <- ragg::agg_png
      } else {
        device_png <- grDevices::png
      }
    }
    dpi <- 300
    device_png(file_png, width = width, height = height, units = "in", ...)
    fn()
    dev.off()
  }

  unlist(out)
}
