# Exploratory NZ labour-market data processing (no figure output).
library(dplyr)
.d <- function(f) here::here("topic07", f)
UR_data<-read.csv(.d('HLF481901_20260326_021746_29.csv'), header = TRUE)
LEED_data<-read.csv(.d('LED327701_20260326_021348_74.csv'), header = TRUE)
otherLM<- read.csv(.d('HLF482001_20260326_041332_26.csv'), header = TRUE)

df_labour_mkt <- left_join(LEED_data,UR_data[1:160,])
names(df_labour_mkt )
df_labour_mkt <- df_labour_mkt %>% left_join(.,otherLM[1:161,]) %>%
  mutate(
    Worker.Separations = as.numeric(Worker.Separations),
    Total.Jobs = as.numeric(Total.Jobs),
    Worker.Accessions = as.numeric(Worker.Accessions),
                                   Persons.Unemployed.in.Labour.Force = as.numeric(Persons.Unemployed.in.Labour.Force)*1000,
                                   Persons.Employed.in.Labour.Force = as.numeric( Persons.Employed.in.Labour.Force)*1000
                                   ) %>%
  mutate(
    sep_rate = Worker.Separations / Persons.Employed.in.Labour.Force ,
    access_rate = Worker.Accessions / Persons.Unemployed.in.Labour.Force
  ) 
         
         summary(df_labour_mkt)