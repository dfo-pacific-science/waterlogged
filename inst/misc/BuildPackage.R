#----------------------------------------------------
# Build and Tests for waterlogged
#----------------------------------------------------

library(usethis)
library(testthat)
library(rhub)
library(devtools)
library(qpdf)
library(testthat)

# Loading unfinished package to memory...
rm(list = ls())
devtools::load_all()
devtools::document()
devtools::test()  # Run tests - all passed March 10th 2026  :)

# Full check
devtools::check(vignettes = FALSE) # Operating system test
# Looking good as of March 10th


# ===================================
## TO FORMALLY INSTALL PACKAGE
# ===================================
# remove.packages("waterlogged")
# install.packages(getwd(), repos = NULL, type = "source")
# remotes::install_git("https://github.com/dfo-pacific-science/waterlogged.git")
# library(waterlogged)
# Installing unfinished package to computer...
# Check on cran against LTR version of R
# devtools::check_win_release()
# citation("waterlogged")




#----------------------------------------------------
# Make logo
#----------------------------------------------------
# See: https://github.com/GuangchuangYu/hexSticker
# library(hexSticker)
# image12.png
# imgurl <- "image12.png"
# sticker(imgurl, package="JoeModelCE", p_size=20, s_x=1, s_y=.65, s_width=.7,
#         filename="logo.png")
