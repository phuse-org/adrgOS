library(dplyr)
library("haven")
# library(commentedout)
require(tidyr, quietly = TRUE)

dm <- haven::read_xpt("dm.xpt")
adsl <- dm %>% mutate(note = "library(notapackage)")
mylocalutils::format_vars(adsl)
