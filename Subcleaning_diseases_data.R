df<-readxl::read_excel("~/Downloads/disease_worked_on_currently.xlsx",
                       sheet = "Disease_ICD_List")


df|>
  distinct(package,icd11_code_LEVEL,.keep_all = TRUE)|>
  count(package)|>View()

  
  filter(n_diseases>1)|>
  distinct(package,.keep_all = TRUE)

