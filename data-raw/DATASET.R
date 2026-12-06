.format_lib <- read.csv("data-raw/format_lib.csv",
                        colClasses =
                          c(pad_align = "integer"))
save(.format_lib, file = "R/sysdata.rda", compress = TRUE)
