
library(dplyr)
library(tidyr)
DF<-readxl::read_excel("../Burden-of-disease-estimation/Outputs/file_ranking_upload.xlsx")|>
mutate(
  `intervention number1`=case_when(is.na(`intervention number1`)~coalesce(`Intervention Number`,`intervention number`),TRUE~`intervention number1`),
)
View(DF)
