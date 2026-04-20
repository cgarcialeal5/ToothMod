install.packages(
     "S7",
      lib = .libPaths()[1],
      repos = c(
        "https://r-multiverse.r-universe.dev",
        "https://cloud.r-project.org"
      ),
     dependencies = TRUE)
file.exists(file.path(.libPaths()[1], "S7"))


remove.packages("S7", lib = .libPaths()[1])
remove.packages("ps", lib = .libPaths()[1])
remove.packages("tidyverse", lib = .libPaths()[1])

version
.libPaths()
Sys.getenv("R_LIBS_USER")


testfile <- file.path(Sys.getenv("R_LIBS_USER"), "test_write.txt")
file.create(testfile)
file.exists(testfile)
unlink(testfile)


dir.create(Sys.getenv("R_LIBS_USER"), recursive = TRUE, showWarnings = FALSE)

testfile <- file.path(Sys.getenv("R_LIBS_USER"), "test_write.txt")
file.create(testfile)
file.exists(testfile)
unlink(testfile)


options(repos = c(CRAN = "https://cloud.r-project.org"))
install.packages("rlang", type = "binary")
