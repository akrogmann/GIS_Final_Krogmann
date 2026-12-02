#Water Quality Data
#Nov 3, 2026
#Adam Krogmann


library(tidyverse)
wqraw <- read.csv("resultphyschem.csv")

wqraw$ResultMeasureValue = as.numeric(wqraw$ResultMeasureValue)

glimpse(wqraw)

#########################

#DO
wqcleanDO <- wqraw %>% 
  select(MonitoringLocationName, CharacteristicName, ResultMeasureValue, ResultMeasure.MeasureUnitCode, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  filter(CharacteristicName == "Dissolved oxygen (DO)") %>% 
  group_by(MonitoringLocationName) %>% 
  filter(!is.na(ResultMeasureValue)) %>% 
  mutate(rangeDO = max(ResultMeasureValue) - min(ResultMeasureValue)) %>% 
  mutate(avgDO = mean(ResultMeasureValue)) %>% 
  mutate(sdDO = sd(ResultMeasureValue)) %>% 
  select(MonitoringLocationName, avgDO, rangeDO, sdDO, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  distinct() %>% 
  ungroup()

write.csv(wqcleanDO, "wqDO_20_26.csv", row.names = FALSE)

#########################


#Sal
wqcleanSAL <- wqraw %>% 
  select(MonitoringLocationName, CharacteristicName, ResultMeasureValue, ResultMeasure.MeasureUnitCode, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  filter(CharacteristicName == "Salinity") %>% 
  group_by(MonitoringLocationName) %>% 
  filter(!is.na(ResultMeasureValue)) %>%
  mutate(avgSAL = mean(ResultMeasureValue)) %>% 
  select(MonitoringLocationName, avgSAL, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  distinct() %>% 
  ungroup()

write.csv(wqcleanSAL, "wqSAL_20_26.csv", row.names = FALSE)

####################################

#Temperature, water
wqcleanTEMP <- wqraw %>% 
  select(MonitoringLocationName, CharacteristicName, ResultMeasureValue, ResultMeasure.MeasureUnitCode, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  filter(CharacteristicName == "Temperature, water") %>% 
  group_by(MonitoringLocationName) %>% 
  filter(!is.na(ResultMeasureValue)) %>%
  mutate(avgTEMP = mean(ResultMeasureValue)) %>% 
  select(MonitoringLocationName, avgTEMP, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  distinct() %>% 
  ungroup()

wqcleanTEMP$temp_cel <- ifelse(wqcleanTEMP$avgTEMP > 60, (wqcleanTEMP$avgTEMP - 32) * 5/9, wqcleanTEMP$avgTEMP)

write.csv(wqcleanTEMP, "wqTEMP_20_26.csv", row.names = FALSE)

####################################

#Total suspended solids
wqcleanTSS <- wqraw %>% 
  select(MonitoringLocationName, CharacteristicName, ResultMeasureValue, ResultMeasure.MeasureUnitCode, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  filter(CharacteristicName == "Total suspended solids") %>% 
  group_by(MonitoringLocationName) %>% 
  filter(!is.na(ResultMeasureValue)) %>%
  mutate(avgTSS = mean(ResultMeasureValue)) %>% 
  select(MonitoringLocationName, avgTSS, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  distinct() %>% 
  ungroup()

write.csv(wqcleanTSS, "wqTSS_20_26.csv", row.names = FALSE)

################################

#pH
wqcleanPH <- wqraw %>% 
  select(MonitoringLocationName, CharacteristicName, ResultMeasureValue, ResultMeasure.MeasureUnitCode, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  filter(CharacteristicName == "pH") %>% 
  group_by(MonitoringLocationName) %>% 
  filter(!is.na(ResultMeasureValue)) %>%
  mutate(avgPH = mean(ResultMeasureValue)) %>% 
  select(MonitoringLocationName, avgPH, ActivityLocation.LatitudeMeasure, ActivityLocation.LongitudeMeasure) %>% 
  distinct() %>% 
  ungroup()

write.csv(wqcleanPH, "wqPH_20_26.csv", row.names = FALSE)
