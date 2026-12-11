adae <- haven::read_xpt(file.path(path$adam, "adae.xpt"))
adsl <- convert_blanks(haven::read_xpt(file.path(path$adam, "adsl.xpt")))
# old <- haven::read_xpt("adold.xpt")
label <- "see notes.csv"

saveRDS(adae, file.path(path$output, "summary.rds"))
haven::write_xpt(adae, "copy.xpt")
