# make_slide_figures.R (nowcast)
# Prepare slide-ready figures:
#  1. Copy the paper's backtest PDF as the hero figure
#  2. Copy the four gallery figures (alignment, bridge, window, DM)
#  3. Copy the coefficient-plot PDF as the deep-dive figure
#  4. Generate a QR code pointing to the package repository
#
# Usage:  Rscript make_slide_figures.R

suppressPackageStartupMessages({
  if (!requireNamespace("qrcode", quietly = TRUE)) {
    install.packages("qrcode", repos = "https://cloud.r-project.org")
  }
  library(qrcode)
})

fig_dir <- "figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

# ------------------------------------------------------------------
# Helper to copy a figure from the paper figures directory
# ------------------------------------------------------------------
copy_fig <- function(src_name, dst_name) {
  src <- file.path("..", "figures", src_name)
  dst <- file.path(fig_dir, dst_name)
  if (!file.exists(src)) {
    stop("Source figure not found: ", src,
         ". Run the paper's make_figures.R first.")
  }
  file.copy(src, dst, overwrite = TRUE)
  cat("Copied", src, "->", dst, "\n")
}

# ------------------------------------------------------------------
# 1. Hero figure: pseudo-real-time bridge nowcast of US real GDP
# ------------------------------------------------------------------
copy_fig("fig2_backtest.pdf", "hero_figure.pdf")

# ------------------------------------------------------------------
# 2. Gallery figures (breadth slide: four function families)
# ------------------------------------------------------------------
copy_fig("fig1_ragged_edge.pdf",  "fig1_ragged_edge.pdf")
copy_fig("fig3_window.pdf",       "fig3_window.pdf")
copy_fig("fig5_dm.pdf",           "fig5_dm.pdf")

# ------------------------------------------------------------------
# 3. Deep-dive figure: full-sample coefficients with 95 per cent CI
# ------------------------------------------------------------------
copy_fig("fig4_coefficients.pdf", "fig4_coefficients.pdf")

# ------------------------------------------------------------------
# 4. QR code to the package repository
# ------------------------------------------------------------------
repo_url <- "https://github.com/charlescoverdale/nowcast"

qr <- qr_code(repo_url, ecl = "M")
png(
  filename = file.path(fig_dir, "qrcode_paper.png"),
  width = 800, height = 800, res = 300, bg = "white"
)
par(mar = rep(0, 4))
plot(qr)
dev.off()

cat("QR code written to", file.path(fig_dir, "qrcode_paper.png"), "\n")
