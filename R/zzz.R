# .onLoad <- function(libname, pkgname) {
#   # Load translations folder
#   i18n_path <- system.file("translations", package = "FreesearchR")
#
#   library(shiny.i18n)
#
#   suppressWarnings({
#     ## Translation init
#     i18n <- shiny.i18n::Translator$new(translation_csvs_path = i18n_path)
#
#     i18n$set_translation_language("en")
#   })
#
#   # Your initialization code here
#   packageStartupMessage("FreesearchR loaded successfully!")
# }
