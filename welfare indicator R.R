###masters thesis analysis

library(tidyverse)
library(readxl)

welfare <- read_excel("API_NGA_DS2_en_excel_v2_2147.xls", skip = 2)

view(welfare)
welfare <- welfare[c(404,526,1258), ]

welf <- welfare[, c(3,49:69)]
view(welf)



twelf <- as.data.frame(t(welf))
view(twelf)
head(twelf)
names(twelf)
summary(twelf)

##making data appropriate
colnames(twelf) <- as.character(unlist(twelf[1, ]))
twelf <- twelf[-1, ]

twelf$Year <- rownames(twelf)
rownames(twelf) <- NULL

twelf <- twelf[, c(ncol(twelf), 1:(ncol(twelf)-1))]

names(twelf) <- c(
  "Year",
  "Undernourishment",
  "Youth_Unemployment",
  "GDP_per_Capita"
)


class(twelf$Youth_Unemployment)

twelf$Undernourishment <- as.numeric(twelf$Undernourishment)
twelf$Youth_Unemployment <- as.numeric(twelf$Youth_Unemployment)
twelf$GDP_per_Capita <- as.numeric(twelf$GDP_per_Capita)
twelf$Year <- as.Date(paste0(twelf$Year, "-01-01"))





#pivoting to long format
twelf_long <- pivot_longer(
  twelf,
  cols = -Year,
  names_to = "Indicator",
  values_to = "Value"
)

##now copying for Tableau
clipr::write_clip(twelf_long)



view(twelf_long)
merged <- merge(ncoregdp, core_rates, by = "Year")
merge_data <- merge(merged, welf, by = "Year")
view(merge_data)


view(merged)
