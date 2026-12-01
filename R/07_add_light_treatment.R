library(readr)
library(readxl)
library(dplyr)
library(lubridate)

lighting <- read_excel("/Users/nanderson/Library/CloudStorage/GoogleDrive-nigel_anderson@brown.edu/.shortcut-targets-by-id/1QnPhsCxHagLxbcgwGcPhBMpzEksptTdA/barberlab_lightingprojects/grandteton_distanceproject/grte_colterbay_lightingschedule_all.xlsx")

names(lighting)

lighting <- lighting %>%
  mutate(date = as.Date(date))

# 2022: use the full distance-project schedule (all 60 nights). The Colter Bay
# sheet keeps only nights without UV bucket trapping (day 1 of each 3-day block).
# Bucket trapping ran on days 2-3 of each block; flag those nights so they can be
# tested or excluded. Per protocol notes, 7/29-7/31 (red 10%) had no trapping.
lighting_2022 <- read_excel("/Users/nanderson/Library/CloudStorage/GoogleDrive-nigel_anderson@brown.edu/.shortcut-targets-by-id/1QnPhsCxHagLxbcgwGcPhBMpzEksptTdA/barberlab_lightingprojects/grandteton_distanceproject/grte_distance_lightingschedule_2022.xlsx") %>%
  mutate(
    date         = as.Date(date),
    block        = "three",
    bucket_night = (days - 1) %% 3 != 0 &
                   !date %in% as.Date(c("2022-07-29", "2022-07-30", "2022-07-31"))
  )

lighting <- bind_rows(
  lighting %>% filter(year(date) != 2022) %>% mutate(bucket_night = FALSE),
  lighting_2022
) %>%
  arrange(date)

stopifnot(
  "2022 schedule should have 60 nights" = sum(year(lighting$date) == 2022) == 60,
  "schedule dates must be unique"       = !anyDuplicated(lighting$date)
)

saveRDS(lighting, "data/data_full.rds")