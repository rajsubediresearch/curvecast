# Collects the app in the folder "browser", with the C engine compiled for the web. Needs Emscripten (emcc).
# Used by the GitHub Action:  Rscript tools/browser.R && Rscript -e 'shinylive::export("browser", "site")'
unlink("browser", recursive = TRUE)
dir.create("browser/functions", recursive = TRUE)
file.copy(list.files("inst/app", full.names = TRUE), "browser", recursive = TRUE)
file.copy(list.files("R", full.names = TRUE), "browser/functions")
file.copy("DESCRIPTION", "browser")
status <- system2("emcc", c("-O2", "-sSIDE_MODULE=1", "-sSUPPORT_LONGJMP=0", paste0("-I", Sys.getenv("R_INCLUDE_DIR", R.home("include"))), "src/curvecast.c", "-o", "browser/curvecast.so"))
if (status != 0) stop("The C engine did not compile.")
