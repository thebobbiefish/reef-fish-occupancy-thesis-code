## MHI occupancy run GENERATED on 2026-11-24 from the author's NWHI_Base_R-Code.txt template,
## because the original MHI RPresence script was not found. Only these tokens were substituted per species:
##   NWHI_Species/ABAB -> MHI_Species/<CODE>; abab/ABAB -> <code>/<CODE>; nwhi_ -> mhi_; global_nwhi -> global_mhi.
## Covariates: MHI_Global.csv (all covariates in one file) used as unitcov; survcov = NULL.
## Species list: the 263 species in MHI_MODELS_MERGED.csv (the original MHI AIC output).
hab<-read.csv(file.choose())
hab<-data.frame(hab,row.names = 1)
obs<-NULL

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ABAB")
getwd()

abab_count<-read.csv("ABAB_count.csv")

abab_count<-data.frame(abab_count,row.names = 1)

abab<-createPao(data=abab_count,unitcov=hab,survcov=obs)

is.pao(abab)

names(abab)
class(abab)

abab$unitcov
abab$survcov

mod1_abab<-occMod(model=list(psi~1,p~1),data=abab,type="so")
mod2_abab<-occMod(model=list(psi~Lat,p~1),data=abab,type="so")
mod3_abab<-occMod(model=list(psi~Long,p~1),data=abab,type="so")
mod4_abab<-occMod(model=list(psi~Lat+Long,p~1),data=abab,type="so")
mod5_abab<-occMod(model=list(psi~Hab,p~1),data=abab,type="so")
mod6_abab<-occMod(model=list(psi~Hab+Depth,p~1),data=abab,type="so")
mod7_abab<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=abab,type="so")
mod8_abab<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=abab,type="so")
mod9_abab<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=abab,type="so")
mod10_abab<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=abab,type="so")
mod11_abab<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=abab,type="so")
mod12_abab<-occMod(model=list(psi~1,p~Effort),data=abab,type="so")
mod13_abab<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=abab,type="so")
mod14_abab<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=abab,type="so")
mod15_abab<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=abab,type="so")
mod16_abab<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=abab,type="so")
mod17_abab<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=abab,type="so")
mod18_abab<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=abab,type="so")
mod19_abab<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=abab,type="so")
mod20_abab<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=abab,type="so")

abab_models<-list(mod1_abab,mod2_abab,mod3_abab,mod4_abab,mod5_abab,mod6_abab,mod7_abab,mod8_abab,mod9_abab,mod10_abab,mod11_abab,mod12_abab,mod13_abab,mod14_abab,mod15_abab,mod16_abab,mod17_abab,mod18_abab,mod19_abab,mod20_abab)
abab_results<-createAicTable(abab_models)
summary(abab_results)
capture.output(abab_results,file="mhi_abab.txt")

write.table((abab_results[["table"]]),file = "mhi_abab_AICTable.csv",sep = ",")

abab.psi.ma<-modAvg(aic.tab=abab_results,param="psi",index = 1:nrow(abab_results$table),conf = 0.95,predict = F,global_mhi)
abab.p.ma<-modAvg(aic.tab=abab_results,param="p",index = 1:nrow(abab_results$table),conf = 0.95,predict = F,global_mhi)

write.table(abab.psi.ma,file="mhi_abab_psi.csv",sep=",")
write.table(abab.p.ma,file="mhi_abab_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ABSO")
getwd()

abso_count<-read.csv("ABSO_count.csv")

abso_count<-data.frame(abso_count,row.names = 1)

abso<-createPao(data=abso_count,unitcov=hab,survcov=obs)

is.pao(abso)

names(abso)
class(abso)

abso$unitcov
abso$survcov

mod1_abso<-occMod(model=list(psi~1,p~1),data=abso,type="so")
mod2_abso<-occMod(model=list(psi~Lat,p~1),data=abso,type="so")
mod3_abso<-occMod(model=list(psi~Long,p~1),data=abso,type="so")
mod4_abso<-occMod(model=list(psi~Lat+Long,p~1),data=abso,type="so")
mod5_abso<-occMod(model=list(psi~Hab,p~1),data=abso,type="so")
mod6_abso<-occMod(model=list(psi~Hab+Depth,p~1),data=abso,type="so")
mod7_abso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=abso,type="so")
mod8_abso<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=abso,type="so")
mod9_abso<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=abso,type="so")
mod10_abso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=abso,type="so")
mod11_abso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=abso,type="so")
mod12_abso<-occMod(model=list(psi~1,p~Effort),data=abso,type="so")
mod13_abso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=abso,type="so")
mod14_abso<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=abso,type="so")
mod15_abso<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=abso,type="so")
mod16_abso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=abso,type="so")
mod17_abso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=abso,type="so")
mod18_abso<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=abso,type="so")
mod19_abso<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=abso,type="so")
mod20_abso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=abso,type="so")

abso_models<-list(mod1_abso,mod2_abso,mod3_abso,mod4_abso,mod5_abso,mod6_abso,mod7_abso,mod8_abso,mod9_abso,mod10_abso,mod11_abso,mod12_abso,mod13_abso,mod14_abso,mod15_abso,mod16_abso,mod17_abso,mod18_abso,mod19_abso,mod20_abso)
abso_results<-createAicTable(abso_models)
summary(abso_results)
capture.output(abso_results,file="mhi_abso.txt")

write.table((abso_results[["table"]]),file = "mhi_abso_AICTable.csv",sep = ",")

abso.psi.ma<-modAvg(aic.tab=abso_results,param="psi",index = 1:nrow(abso_results$table),conf = 0.95,predict = F,global_mhi)
abso.p.ma<-modAvg(aic.tab=abso_results,param="p",index = 1:nrow(abso_results$table),conf = 0.95,predict = F,global_mhi)

write.table(abso.psi.ma,file="mhi_abso_psi.csv",sep=",")
write.table(abso.p.ma,file="mhi_abso_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ABVA")
getwd()

abva_count<-read.csv("ABVA_count.csv")

abva_count<-data.frame(abva_count,row.names = 1)

abva<-createPao(data=abva_count,unitcov=hab,survcov=obs)

is.pao(abva)

names(abva)
class(abva)

abva$unitcov
abva$survcov

mod1_abva<-occMod(model=list(psi~1,p~1),data=abva,type="so")
mod2_abva<-occMod(model=list(psi~Lat,p~1),data=abva,type="so")
mod3_abva<-occMod(model=list(psi~Long,p~1),data=abva,type="so")
mod4_abva<-occMod(model=list(psi~Lat+Long,p~1),data=abva,type="so")
mod5_abva<-occMod(model=list(psi~Hab,p~1),data=abva,type="so")
mod6_abva<-occMod(model=list(psi~Hab+Depth,p~1),data=abva,type="so")
mod7_abva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=abva,type="so")
mod8_abva<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=abva,type="so")
mod9_abva<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=abva,type="so")
mod10_abva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=abva,type="so")
mod11_abva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=abva,type="so")
mod12_abva<-occMod(model=list(psi~1,p~Effort),data=abva,type="so")
mod13_abva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=abva,type="so")
mod14_abva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=abva,type="so")
mod15_abva<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=abva,type="so")
mod16_abva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=abva,type="so")
mod17_abva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=abva,type="so")
mod18_abva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=abva,type="so")
mod19_abva<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=abva,type="so")
mod20_abva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=abva,type="so")

abva_models<-list(mod1_abva,mod2_abva,mod3_abva,mod4_abva,mod5_abva,mod6_abva,mod7_abva,mod8_abva,mod9_abva,mod10_abva,mod11_abva,mod12_abva,mod13_abva,mod14_abva,mod15_abva,mod16_abva,mod17_abva,mod18_abva,mod19_abva,mod20_abva)
abva_results<-createAicTable(abva_models)
summary(abva_results)
capture.output(abva_results,file="mhi_abva.txt")

write.table((abva_results[["table"]]),file = "mhi_abva_AICTable.csv",sep = ",")

abva.psi.ma<-modAvg(aic.tab=abva_results,param="psi",index = 1:nrow(abva_results$table),conf = 0.95,predict = F,global_mhi)
abva.p.ma<-modAvg(aic.tab=abva_results,param="p",index = 1:nrow(abva_results$table),conf = 0.95,predict = F,global_mhi)

write.table(abva.psi.ma,file="mhi_abva_psi.csv",sep=",")
write.table(abva.p.ma,file="mhi_abva_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACAC")
getwd()

acac_count<-read.csv("ACAC_count.csv")

acac_count<-data.frame(acac_count,row.names = 1)

acac<-createPao(data=acac_count,unitcov=hab,survcov=obs)

is.pao(acac)

names(acac)
class(acac)

acac$unitcov
acac$survcov

mod1_acac<-occMod(model=list(psi~1,p~1),data=acac,type="so")
mod2_acac<-occMod(model=list(psi~Lat,p~1),data=acac,type="so")
mod3_acac<-occMod(model=list(psi~Long,p~1),data=acac,type="so")
mod4_acac<-occMod(model=list(psi~Lat+Long,p~1),data=acac,type="so")
mod5_acac<-occMod(model=list(psi~Hab,p~1),data=acac,type="so")
mod6_acac<-occMod(model=list(psi~Hab+Depth,p~1),data=acac,type="so")
mod7_acac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acac,type="so")
mod8_acac<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acac,type="so")
mod9_acac<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acac,type="so")
mod10_acac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acac,type="so")
mod11_acac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acac,type="so")
mod12_acac<-occMod(model=list(psi~1,p~Effort),data=acac,type="so")
mod13_acac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acac,type="so")
mod14_acac<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acac,type="so")
mod15_acac<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acac,type="so")
mod16_acac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acac,type="so")
mod17_acac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acac,type="so")
mod18_acac<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acac,type="so")
mod19_acac<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acac,type="so")
mod20_acac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acac,type="so")

acac_models<-list(mod1_acac,mod2_acac,mod3_acac,mod4_acac,mod5_acac,mod6_acac,mod7_acac,mod8_acac,mod9_acac,mod10_acac,mod11_acac,mod12_acac,mod13_acac,mod14_acac,mod15_acac,mod16_acac,mod17_acac,mod18_acac,mod19_acac,mod20_acac)
acac_results<-createAicTable(acac_models)
summary(acac_results)
capture.output(acac_results,file="mhi_acac.txt")

write.table((acac_results[["table"]]),file = "mhi_acac_AICTable.csv",sep = ",")

acac.psi.ma<-modAvg(aic.tab=acac_results,param="psi",index = 1:nrow(acac_results$table),conf = 0.95,predict = F,global_mhi)
acac.p.ma<-modAvg(aic.tab=acac_results,param="p",index = 1:nrow(acac_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acac.psi.ma,file="mhi_acac_psi.csv",sep=",")
write.table(acac.p.ma,file="mhi_acac_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACAN")
getwd()

acan_count<-read.csv("ACAN_count.csv")

acan_count<-data.frame(acan_count,row.names = 1)

acan<-createPao(data=acan_count,unitcov=hab,survcov=obs)

is.pao(acan)

names(acan)
class(acan)

acan$unitcov
acan$survcov

mod1_acan<-occMod(model=list(psi~1,p~1),data=acan,type="so")
mod2_acan<-occMod(model=list(psi~Lat,p~1),data=acan,type="so")
mod3_acan<-occMod(model=list(psi~Long,p~1),data=acan,type="so")
mod4_acan<-occMod(model=list(psi~Lat+Long,p~1),data=acan,type="so")
mod5_acan<-occMod(model=list(psi~Hab,p~1),data=acan,type="so")
mod6_acan<-occMod(model=list(psi~Hab+Depth,p~1),data=acan,type="so")
mod7_acan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acan,type="so")
mod8_acan<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acan,type="so")
mod9_acan<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acan,type="so")
mod10_acan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acan,type="so")
mod11_acan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acan,type="so")
mod12_acan<-occMod(model=list(psi~1,p~Effort),data=acan,type="so")
mod13_acan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acan,type="so")
mod14_acan<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acan,type="so")
mod15_acan<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acan,type="so")
mod16_acan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acan,type="so")
mod17_acan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acan,type="so")
mod18_acan<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acan,type="so")
mod19_acan<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acan,type="so")
mod20_acan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acan,type="so")

acan_models<-list(mod1_acan,mod2_acan,mod3_acan,mod4_acan,mod5_acan,mod6_acan,mod7_acan,mod8_acan,mod9_acan,mod10_acan,mod11_acan,mod12_acan,mod13_acan,mod14_acan,mod15_acan,mod16_acan,mod17_acan,mod18_acan,mod19_acan,mod20_acan)
acan_results<-createAicTable(acan_models)
summary(acan_results)
capture.output(acan_results,file="mhi_acan.txt")

write.table((acan_results[["table"]]),file = "mhi_acan_AICTable.csv",sep = ",")

acan.psi.ma<-modAvg(aic.tab=acan_results,param="psi",index = 1:nrow(acan_results$table),conf = 0.95,predict = F,global_mhi)
acan.p.ma<-modAvg(aic.tab=acan_results,param="p",index = 1:nrow(acan_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acan.psi.ma,file="mhi_acan_psi.csv",sep=",")
write.table(acan.p.ma,file="mhi_acan_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACBL")
getwd()

acbl_count<-read.csv("ACBL_count.csv")

acbl_count<-data.frame(acbl_count,row.names = 1)

acbl<-createPao(data=acbl_count,unitcov=hab,survcov=obs)

is.pao(acbl)

names(acbl)
class(acbl)

acbl$unitcov
acbl$survcov

mod1_acbl<-occMod(model=list(psi~1,p~1),data=acbl,type="so")
mod2_acbl<-occMod(model=list(psi~Lat,p~1),data=acbl,type="so")
mod3_acbl<-occMod(model=list(psi~Long,p~1),data=acbl,type="so")
mod4_acbl<-occMod(model=list(psi~Lat+Long,p~1),data=acbl,type="so")
mod5_acbl<-occMod(model=list(psi~Hab,p~1),data=acbl,type="so")
mod6_acbl<-occMod(model=list(psi~Hab+Depth,p~1),data=acbl,type="so")
mod7_acbl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acbl,type="so")
mod8_acbl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acbl,type="so")
mod9_acbl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acbl,type="so")
mod10_acbl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acbl,type="so")
mod11_acbl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acbl,type="so")
mod12_acbl<-occMod(model=list(psi~1,p~Effort),data=acbl,type="so")
mod13_acbl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acbl,type="so")
mod14_acbl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acbl,type="so")
mod15_acbl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acbl,type="so")
mod16_acbl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acbl,type="so")
mod17_acbl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acbl,type="so")
mod18_acbl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acbl,type="so")
mod19_acbl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acbl,type="so")
mod20_acbl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acbl,type="so")

acbl_models<-list(mod1_acbl,mod2_acbl,mod3_acbl,mod4_acbl,mod5_acbl,mod6_acbl,mod7_acbl,mod8_acbl,mod9_acbl,mod10_acbl,mod11_acbl,mod12_acbl,mod13_acbl,mod14_acbl,mod15_acbl,mod16_acbl,mod17_acbl,mod18_acbl,mod19_acbl,mod20_acbl)
acbl_results<-createAicTable(acbl_models)
summary(acbl_results)
capture.output(acbl_results,file="mhi_acbl.txt")

write.table((acbl_results[["table"]]),file = "mhi_acbl_AICTable.csv",sep = ",")

acbl.psi.ma<-modAvg(aic.tab=acbl_results,param="psi",index = 1:nrow(acbl_results$table),conf = 0.95,predict = F,global_mhi)
acbl.p.ma<-modAvg(aic.tab=acbl_results,param="p",index = 1:nrow(acbl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acbl.psi.ma,file="mhi_acbl_psi.csv",sep=",")
write.table(acbl.p.ma,file="mhi_acbl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACDU")
getwd()

acdu_count<-read.csv("ACDU_count.csv")

acdu_count<-data.frame(acdu_count,row.names = 1)

acdu<-createPao(data=acdu_count,unitcov=hab,survcov=obs)

is.pao(acdu)

names(acdu)
class(acdu)

acdu$unitcov
acdu$survcov

mod1_acdu<-occMod(model=list(psi~1,p~1),data=acdu,type="so")
mod2_acdu<-occMod(model=list(psi~Lat,p~1),data=acdu,type="so")
mod3_acdu<-occMod(model=list(psi~Long,p~1),data=acdu,type="so")
mod4_acdu<-occMod(model=list(psi~Lat+Long,p~1),data=acdu,type="so")
mod5_acdu<-occMod(model=list(psi~Hab,p~1),data=acdu,type="so")
mod6_acdu<-occMod(model=list(psi~Hab+Depth,p~1),data=acdu,type="so")
mod7_acdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acdu,type="so")
mod8_acdu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acdu,type="so")
mod9_acdu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acdu,type="so")
mod10_acdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acdu,type="so")
mod11_acdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acdu,type="so")
mod12_acdu<-occMod(model=list(psi~1,p~Effort),data=acdu,type="so")
mod13_acdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acdu,type="so")
mod14_acdu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acdu,type="so")
mod15_acdu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acdu,type="so")
mod16_acdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acdu,type="so")
mod17_acdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acdu,type="so")
mod18_acdu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acdu,type="so")
mod19_acdu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acdu,type="so")
mod20_acdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acdu,type="so")

acdu_models<-list(mod1_acdu,mod2_acdu,mod3_acdu,mod4_acdu,mod5_acdu,mod6_acdu,mod7_acdu,mod8_acdu,mod9_acdu,mod10_acdu,mod11_acdu,mod12_acdu,mod13_acdu,mod14_acdu,mod15_acdu,mod16_acdu,mod17_acdu,mod18_acdu,mod19_acdu,mod20_acdu)
acdu_results<-createAicTable(acdu_models)
summary(acdu_results)
capture.output(acdu_results,file="mhi_acdu.txt")

write.table((acdu_results[["table"]]),file = "mhi_acdu_AICTable.csv",sep = ",")

acdu.psi.ma<-modAvg(aic.tab=acdu_results,param="psi",index = 1:nrow(acdu_results$table),conf = 0.95,predict = F,global_mhi)
acdu.p.ma<-modAvg(aic.tab=acdu_results,param="p",index = 1:nrow(acdu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acdu.psi.ma,file="mhi_acdu_psi.csv",sep=",")
write.table(acdu.p.ma,file="mhi_acdu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACGU")
getwd()

acgu_count<-read.csv("ACGU_count.csv")

acgu_count<-data.frame(acgu_count,row.names = 1)

acgu<-createPao(data=acgu_count,unitcov=hab,survcov=obs)

is.pao(acgu)

names(acgu)
class(acgu)

acgu$unitcov
acgu$survcov

mod1_acgu<-occMod(model=list(psi~1,p~1),data=acgu,type="so")
mod2_acgu<-occMod(model=list(psi~Lat,p~1),data=acgu,type="so")
mod3_acgu<-occMod(model=list(psi~Long,p~1),data=acgu,type="so")
mod4_acgu<-occMod(model=list(psi~Lat+Long,p~1),data=acgu,type="so")
mod5_acgu<-occMod(model=list(psi~Hab,p~1),data=acgu,type="so")
mod6_acgu<-occMod(model=list(psi~Hab+Depth,p~1),data=acgu,type="so")
mod7_acgu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acgu,type="so")
mod8_acgu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acgu,type="so")
mod9_acgu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acgu,type="so")
mod10_acgu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acgu,type="so")
mod11_acgu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acgu,type="so")
mod12_acgu<-occMod(model=list(psi~1,p~Effort),data=acgu,type="so")
mod13_acgu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acgu,type="so")
mod14_acgu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acgu,type="so")
mod15_acgu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acgu,type="so")
mod16_acgu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acgu,type="so")
mod17_acgu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acgu,type="so")
mod18_acgu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acgu,type="so")
mod19_acgu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acgu,type="so")
mod20_acgu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acgu,type="so")

acgu_models<-list(mod1_acgu,mod2_acgu,mod3_acgu,mod4_acgu,mod5_acgu,mod6_acgu,mod7_acgu,mod8_acgu,mod9_acgu,mod10_acgu,mod11_acgu,mod12_acgu,mod13_acgu,mod14_acgu,mod15_acgu,mod16_acgu,mod17_acgu,mod18_acgu,mod19_acgu,mod20_acgu)
acgu_results<-createAicTable(acgu_models)
summary(acgu_results)
capture.output(acgu_results,file="mhi_acgu.txt")

write.table((acgu_results[["table"]]),file = "mhi_acgu_AICTable.csv",sep = ",")

acgu.psi.ma<-modAvg(aic.tab=acgu_results,param="psi",index = 1:nrow(acgu_results$table),conf = 0.95,predict = F,global_mhi)
acgu.p.ma<-modAvg(aic.tab=acgu_results,param="p",index = 1:nrow(acgu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acgu.psi.ma,file="mhi_acgu_psi.csv",sep=",")
write.table(acgu.p.ma,file="mhi_acgu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACLE")
getwd()

acle_count<-read.csv("ACLE_count.csv")

acle_count<-data.frame(acle_count,row.names = 1)

acle<-createPao(data=acle_count,unitcov=hab,survcov=obs)

is.pao(acle)

names(acle)
class(acle)

acle$unitcov
acle$survcov

mod1_acle<-occMod(model=list(psi~1,p~1),data=acle,type="so")
mod2_acle<-occMod(model=list(psi~Lat,p~1),data=acle,type="so")
mod3_acle<-occMod(model=list(psi~Long,p~1),data=acle,type="so")
mod4_acle<-occMod(model=list(psi~Lat+Long,p~1),data=acle,type="so")
mod5_acle<-occMod(model=list(psi~Hab,p~1),data=acle,type="so")
mod6_acle<-occMod(model=list(psi~Hab+Depth,p~1),data=acle,type="so")
mod7_acle<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acle,type="so")
mod8_acle<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acle,type="so")
mod9_acle<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acle,type="so")
mod10_acle<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acle,type="so")
mod11_acle<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acle,type="so")
mod12_acle<-occMod(model=list(psi~1,p~Effort),data=acle,type="so")
mod13_acle<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acle,type="so")
mod14_acle<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acle,type="so")
mod15_acle<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acle,type="so")
mod16_acle<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acle,type="so")
mod17_acle<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acle,type="so")
mod18_acle<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acle,type="so")
mod19_acle<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acle,type="so")
mod20_acle<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acle,type="so")

acle_models<-list(mod1_acle,mod2_acle,mod3_acle,mod4_acle,mod5_acle,mod6_acle,mod7_acle,mod8_acle,mod9_acle,mod10_acle,mod11_acle,mod12_acle,mod13_acle,mod14_acle,mod15_acle,mod16_acle,mod17_acle,mod18_acle,mod19_acle,mod20_acle)
acle_results<-createAicTable(acle_models)
summary(acle_results)
capture.output(acle_results,file="mhi_acle.txt")

write.table((acle_results[["table"]]),file = "mhi_acle_AICTable.csv",sep = ",")

acle.psi.ma<-modAvg(aic.tab=acle_results,param="psi",index = 1:nrow(acle_results$table),conf = 0.95,predict = F,global_mhi)
acle.p.ma<-modAvg(aic.tab=acle_results,param="p",index = 1:nrow(acle_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acle.psi.ma,file="mhi_acle_psi.csv",sep=",")
write.table(acle.p.ma,file="mhi_acle_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACNC")
getwd()

acnc_count<-read.csv("ACNC_count.csv")

acnc_count<-data.frame(acnc_count,row.names = 1)

acnc<-createPao(data=acnc_count,unitcov=hab,survcov=obs)

is.pao(acnc)

names(acnc)
class(acnc)

acnc$unitcov
acnc$survcov

mod1_acnc<-occMod(model=list(psi~1,p~1),data=acnc,type="so")
mod2_acnc<-occMod(model=list(psi~Lat,p~1),data=acnc,type="so")
mod3_acnc<-occMod(model=list(psi~Long,p~1),data=acnc,type="so")
mod4_acnc<-occMod(model=list(psi~Lat+Long,p~1),data=acnc,type="so")
mod5_acnc<-occMod(model=list(psi~Hab,p~1),data=acnc,type="so")
mod6_acnc<-occMod(model=list(psi~Hab+Depth,p~1),data=acnc,type="so")
mod7_acnc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acnc,type="so")
mod8_acnc<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acnc,type="so")
mod9_acnc<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acnc,type="so")
mod10_acnc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acnc,type="so")
mod11_acnc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acnc,type="so")
mod12_acnc<-occMod(model=list(psi~1,p~Effort),data=acnc,type="so")
mod13_acnc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acnc,type="so")
mod14_acnc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acnc,type="so")
mod15_acnc<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acnc,type="so")
mod16_acnc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acnc,type="so")
mod17_acnc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acnc,type="so")
mod18_acnc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acnc,type="so")
mod19_acnc<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acnc,type="so")
mod20_acnc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acnc,type="so")

acnc_models<-list(mod1_acnc,mod2_acnc,mod3_acnc,mod4_acnc,mod5_acnc,mod6_acnc,mod7_acnc,mod8_acnc,mod9_acnc,mod10_acnc,mod11_acnc,mod12_acnc,mod13_acnc,mod14_acnc,mod15_acnc,mod16_acnc,mod17_acnc,mod18_acnc,mod19_acnc,mod20_acnc)
acnc_results<-createAicTable(acnc_models)
summary(acnc_results)
capture.output(acnc_results,file="mhi_acnc.txt")

write.table((acnc_results[["table"]]),file = "mhi_acnc_AICTable.csv",sep = ",")

acnc.psi.ma<-modAvg(aic.tab=acnc_results,param="psi",index = 1:nrow(acnc_results$table),conf = 0.95,predict = F,global_mhi)
acnc.p.ma<-modAvg(aic.tab=acnc_results,param="p",index = 1:nrow(acnc_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acnc.psi.ma,file="mhi_acnc_psi.csv",sep=",")
write.table(acnc.p.ma,file="mhi_acnc_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACNF")
getwd()

acnf_count<-read.csv("ACNF_count.csv")

acnf_count<-data.frame(acnf_count,row.names = 1)

acnf<-createPao(data=acnf_count,unitcov=hab,survcov=obs)

is.pao(acnf)

names(acnf)
class(acnf)

acnf$unitcov
acnf$survcov

mod1_acnf<-occMod(model=list(psi~1,p~1),data=acnf,type="so")
mod2_acnf<-occMod(model=list(psi~Lat,p~1),data=acnf,type="so")
mod3_acnf<-occMod(model=list(psi~Long,p~1),data=acnf,type="so")
mod4_acnf<-occMod(model=list(psi~Lat+Long,p~1),data=acnf,type="so")
mod5_acnf<-occMod(model=list(psi~Hab,p~1),data=acnf,type="so")
mod6_acnf<-occMod(model=list(psi~Hab+Depth,p~1),data=acnf,type="so")
mod7_acnf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acnf,type="so")
mod8_acnf<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acnf,type="so")
mod9_acnf<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acnf,type="so")
mod10_acnf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acnf,type="so")
mod11_acnf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acnf,type="so")
mod12_acnf<-occMod(model=list(psi~1,p~Effort),data=acnf,type="so")
mod13_acnf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acnf,type="so")
mod14_acnf<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acnf,type="so")
mod15_acnf<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acnf,type="so")
mod16_acnf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acnf,type="so")
mod17_acnf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acnf,type="so")
mod18_acnf<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acnf,type="so")
mod19_acnf<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acnf,type="so")
mod20_acnf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acnf,type="so")

acnf_models<-list(mod1_acnf,mod2_acnf,mod3_acnf,mod4_acnf,mod5_acnf,mod6_acnf,mod7_acnf,mod8_acnf,mod9_acnf,mod10_acnf,mod11_acnf,mod12_acnf,mod13_acnf,mod14_acnf,mod15_acnf,mod16_acnf,mod17_acnf,mod18_acnf,mod19_acnf,mod20_acnf)
acnf_results<-createAicTable(acnf_models)
summary(acnf_results)
capture.output(acnf_results,file="mhi_acnf.txt")

write.table((acnf_results[["table"]]),file = "mhi_acnf_AICTable.csv",sep = ",")

acnf.psi.ma<-modAvg(aic.tab=acnf_results,param="psi",index = 1:nrow(acnf_results$table),conf = 0.95,predict = F,global_mhi)
acnf.p.ma<-modAvg(aic.tab=acnf_results,param="p",index = 1:nrow(acnf_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acnf.psi.ma,file="mhi_acnf_psi.csv",sep=",")
write.table(acnf.p.ma,file="mhi_acnf_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACNR")
getwd()

acnr_count<-read.csv("ACNR_count.csv")

acnr_count<-data.frame(acnr_count,row.names = 1)

acnr<-createPao(data=acnr_count,unitcov=hab,survcov=obs)

is.pao(acnr)

names(acnr)
class(acnr)

acnr$unitcov
acnr$survcov

mod1_acnr<-occMod(model=list(psi~1,p~1),data=acnr,type="so")
mod2_acnr<-occMod(model=list(psi~Lat,p~1),data=acnr,type="so")
mod3_acnr<-occMod(model=list(psi~Long,p~1),data=acnr,type="so")
mod4_acnr<-occMod(model=list(psi~Lat+Long,p~1),data=acnr,type="so")
mod5_acnr<-occMod(model=list(psi~Hab,p~1),data=acnr,type="so")
mod6_acnr<-occMod(model=list(psi~Hab+Depth,p~1),data=acnr,type="so")
mod7_acnr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acnr,type="so")
mod8_acnr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acnr,type="so")
mod9_acnr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acnr,type="so")
mod10_acnr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acnr,type="so")
mod11_acnr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acnr,type="so")
mod12_acnr<-occMod(model=list(psi~1,p~Effort),data=acnr,type="so")
mod13_acnr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acnr,type="so")
mod14_acnr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acnr,type="so")
mod15_acnr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acnr,type="so")
mod16_acnr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acnr,type="so")
mod17_acnr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acnr,type="so")
mod18_acnr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acnr,type="so")
mod19_acnr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acnr,type="so")
mod20_acnr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acnr,type="so")

acnr_models<-list(mod1_acnr,mod2_acnr,mod3_acnr,mod4_acnr,mod5_acnr,mod6_acnr,mod7_acnr,mod8_acnr,mod9_acnr,mod10_acnr,mod11_acnr,mod12_acnr,mod13_acnr,mod14_acnr,mod15_acnr,mod16_acnr,mod17_acnr,mod18_acnr,mod19_acnr,mod20_acnr)
acnr_results<-createAicTable(acnr_models)
summary(acnr_results)
capture.output(acnr_results,file="mhi_acnr.txt")

write.table((acnr_results[["table"]]),file = "mhi_acnr_AICTable.csv",sep = ",")

acnr.psi.ma<-modAvg(aic.tab=acnr_results,param="psi",index = 1:nrow(acnr_results$table),conf = 0.95,predict = F,global_mhi)
acnr.p.ma<-modAvg(aic.tab=acnr_results,param="p",index = 1:nrow(acnr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acnr.psi.ma,file="mhi_acnr_psi.csv",sep=",")
write.table(acnr.p.ma,file="mhi_acnr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACOL")
getwd()

acol_count<-read.csv("ACOL_count.csv")

acol_count<-data.frame(acol_count,row.names = 1)

acol<-createPao(data=acol_count,unitcov=hab,survcov=obs)

is.pao(acol)

names(acol)
class(acol)

acol$unitcov
acol$survcov

mod1_acol<-occMod(model=list(psi~1,p~1),data=acol,type="so")
mod2_acol<-occMod(model=list(psi~Lat,p~1),data=acol,type="so")
mod3_acol<-occMod(model=list(psi~Long,p~1),data=acol,type="so")
mod4_acol<-occMod(model=list(psi~Lat+Long,p~1),data=acol,type="so")
mod5_acol<-occMod(model=list(psi~Hab,p~1),data=acol,type="so")
mod6_acol<-occMod(model=list(psi~Hab+Depth,p~1),data=acol,type="so")
mod7_acol<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acol,type="so")
mod8_acol<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acol,type="so")
mod9_acol<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acol,type="so")
mod10_acol<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acol,type="so")
mod11_acol<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acol,type="so")
mod12_acol<-occMod(model=list(psi~1,p~Effort),data=acol,type="so")
mod13_acol<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acol,type="so")
mod14_acol<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acol,type="so")
mod15_acol<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acol,type="so")
mod16_acol<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acol,type="so")
mod17_acol<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acol,type="so")
mod18_acol<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acol,type="so")
mod19_acol<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acol,type="so")
mod20_acol<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acol,type="so")

acol_models<-list(mod1_acol,mod2_acol,mod3_acol,mod4_acol,mod5_acol,mod6_acol,mod7_acol,mod8_acol,mod9_acol,mod10_acol,mod11_acol,mod12_acol,mod13_acol,mod14_acol,mod15_acol,mod16_acol,mod17_acol,mod18_acol,mod19_acol,mod20_acol)
acol_results<-createAicTable(acol_models)
summary(acol_results)
capture.output(acol_results,file="mhi_acol.txt")

write.table((acol_results[["table"]]),file = "mhi_acol_AICTable.csv",sep = ",")

acol.psi.ma<-modAvg(aic.tab=acol_results,param="psi",index = 1:nrow(acol_results$table),conf = 0.95,predict = F,global_mhi)
acol.p.ma<-modAvg(aic.tab=acol_results,param="p",index = 1:nrow(acol_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acol.psi.ma,file="mhi_acol_psi.csv",sep=",")
write.table(acol.p.ma,file="mhi_acol_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACTH")
getwd()

acth_count<-read.csv("ACTH_count.csv")

acth_count<-data.frame(acth_count,row.names = 1)

acth<-createPao(data=acth_count,unitcov=hab,survcov=obs)

is.pao(acth)

names(acth)
class(acth)

acth$unitcov
acth$survcov

mod1_acth<-occMod(model=list(psi~1,p~1),data=acth,type="so")
mod2_acth<-occMod(model=list(psi~Lat,p~1),data=acth,type="so")
mod3_acth<-occMod(model=list(psi~Long,p~1),data=acth,type="so")
mod4_acth<-occMod(model=list(psi~Lat+Long,p~1),data=acth,type="so")
mod5_acth<-occMod(model=list(psi~Hab,p~1),data=acth,type="so")
mod6_acth<-occMod(model=list(psi~Hab+Depth,p~1),data=acth,type="so")
mod7_acth<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acth,type="so")
mod8_acth<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acth,type="so")
mod9_acth<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acth,type="so")
mod10_acth<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acth,type="so")
mod11_acth<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acth,type="so")
mod12_acth<-occMod(model=list(psi~1,p~Effort),data=acth,type="so")
mod13_acth<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acth,type="so")
mod14_acth<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acth,type="so")
mod15_acth<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acth,type="so")
mod16_acth<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acth,type="so")
mod17_acth<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acth,type="so")
mod18_acth<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acth,type="so")
mod19_acth<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acth,type="so")
mod20_acth<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acth,type="so")

acth_models<-list(mod1_acth,mod2_acth,mod3_acth,mod4_acth,mod5_acth,mod6_acth,mod7_acth,mod8_acth,mod9_acth,mod10_acth,mod11_acth,mod12_acth,mod13_acth,mod14_acth,mod15_acth,mod16_acth,mod17_acth,mod18_acth,mod19_acth,mod20_acth)
acth_results<-createAicTable(acth_models)
summary(acth_results)
capture.output(acth_results,file="mhi_acth.txt")

write.table((acth_results[["table"]]),file = "mhi_acth_AICTable.csv",sep = ",")

acth.psi.ma<-modAvg(aic.tab=acth_results,param="psi",index = 1:nrow(acth_results$table),conf = 0.95,predict = F,global_mhi)
acth.p.ma<-modAvg(aic.tab=acth_results,param="p",index = 1:nrow(acth_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acth.psi.ma,file="mhi_acth_psi.csv",sep=",")
write.table(acth.p.ma,file="mhi_acth_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACTR")
getwd()

actr_count<-read.csv("ACTR_count.csv")

actr_count<-data.frame(actr_count,row.names = 1)

actr<-createPao(data=actr_count,unitcov=hab,survcov=obs)

is.pao(actr)

names(actr)
class(actr)

actr$unitcov
actr$survcov

mod1_actr<-occMod(model=list(psi~1,p~1),data=actr,type="so")
mod2_actr<-occMod(model=list(psi~Lat,p~1),data=actr,type="so")
mod3_actr<-occMod(model=list(psi~Long,p~1),data=actr,type="so")
mod4_actr<-occMod(model=list(psi~Lat+Long,p~1),data=actr,type="so")
mod5_actr<-occMod(model=list(psi~Hab,p~1),data=actr,type="so")
mod6_actr<-occMod(model=list(psi~Hab+Depth,p~1),data=actr,type="so")
mod7_actr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=actr,type="so")
mod8_actr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=actr,type="so")
mod9_actr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=actr,type="so")
mod10_actr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=actr,type="so")
mod11_actr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=actr,type="so")
mod12_actr<-occMod(model=list(psi~1,p~Effort),data=actr,type="so")
mod13_actr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=actr,type="so")
mod14_actr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=actr,type="so")
mod15_actr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=actr,type="so")
mod16_actr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=actr,type="so")
mod17_actr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=actr,type="so")
mod18_actr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=actr,type="so")
mod19_actr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=actr,type="so")
mod20_actr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=actr,type="so")

actr_models<-list(mod1_actr,mod2_actr,mod3_actr,mod4_actr,mod5_actr,mod6_actr,mod7_actr,mod8_actr,mod9_actr,mod10_actr,mod11_actr,mod12_actr,mod13_actr,mod14_actr,mod15_actr,mod16_actr,mod17_actr,mod18_actr,mod19_actr,mod20_actr)
actr_results<-createAicTable(actr_models)
summary(actr_results)
capture.output(actr_results,file="mhi_actr.txt")

write.table((actr_results[["table"]]),file = "mhi_actr_AICTable.csv",sep = ",")

actr.psi.ma<-modAvg(aic.tab=actr_results,param="psi",index = 1:nrow(actr_results$table),conf = 0.95,predict = F,global_mhi)
actr.p.ma<-modAvg(aic.tab=actr_results,param="p",index = 1:nrow(actr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(actr.psi.ma,file="mhi_actr_psi.csv",sep=",")
write.table(actr.p.ma,file="mhi_actr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ACXA")
getwd()

acxa_count<-read.csv("ACXA_count.csv")

acxa_count<-data.frame(acxa_count,row.names = 1)

acxa<-createPao(data=acxa_count,unitcov=hab,survcov=obs)

is.pao(acxa)

names(acxa)
class(acxa)

acxa$unitcov
acxa$survcov

mod1_acxa<-occMod(model=list(psi~1,p~1),data=acxa,type="so")
mod2_acxa<-occMod(model=list(psi~Lat,p~1),data=acxa,type="so")
mod3_acxa<-occMod(model=list(psi~Long,p~1),data=acxa,type="so")
mod4_acxa<-occMod(model=list(psi~Lat+Long,p~1),data=acxa,type="so")
mod5_acxa<-occMod(model=list(psi~Hab,p~1),data=acxa,type="so")
mod6_acxa<-occMod(model=list(psi~Hab+Depth,p~1),data=acxa,type="so")
mod7_acxa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acxa,type="so")
mod8_acxa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acxa,type="so")
mod9_acxa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acxa,type="so")
mod10_acxa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acxa,type="so")
mod11_acxa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acxa,type="so")
mod12_acxa<-occMod(model=list(psi~1,p~Effort),data=acxa,type="so")
mod13_acxa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acxa,type="so")
mod14_acxa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acxa,type="so")
mod15_acxa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acxa,type="so")
mod16_acxa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acxa,type="so")
mod17_acxa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acxa,type="so")
mod18_acxa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acxa,type="so")
mod19_acxa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acxa,type="so")
mod20_acxa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acxa,type="so")

acxa_models<-list(mod1_acxa,mod2_acxa,mod3_acxa,mod4_acxa,mod5_acxa,mod6_acxa,mod7_acxa,mod8_acxa,mod9_acxa,mod10_acxa,mod11_acxa,mod12_acxa,mod13_acxa,mod14_acxa,mod15_acxa,mod16_acxa,mod17_acxa,mod18_acxa,mod19_acxa,mod20_acxa)
acxa_results<-createAicTable(acxa_models)
summary(acxa_results)
capture.output(acxa_results,file="mhi_acxa.txt")

write.table((acxa_results[["table"]]),file = "mhi_acxa_AICTable.csv",sep = ",")

acxa.psi.ma<-modAvg(aic.tab=acxa_results,param="psi",index = 1:nrow(acxa_results$table),conf = 0.95,predict = F,global_mhi)
acxa.p.ma<-modAvg(aic.tab=acxa_results,param="p",index = 1:nrow(acxa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(acxa.psi.ma,file="mhi_acxa_psi.csv",sep=",")
write.table(acxa.p.ma,file="mhi_acxa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/AENA")
getwd()

aena_count<-read.csv("AENA_count.csv")

aena_count<-data.frame(aena_count,row.names = 1)

aena<-createPao(data=aena_count,unitcov=hab,survcov=obs)

is.pao(aena)

names(aena)
class(aena)

aena$unitcov
aena$survcov

mod1_aena<-occMod(model=list(psi~1,p~1),data=aena,type="so")
mod2_aena<-occMod(model=list(psi~Lat,p~1),data=aena,type="so")
mod3_aena<-occMod(model=list(psi~Long,p~1),data=aena,type="so")
mod4_aena<-occMod(model=list(psi~Lat+Long,p~1),data=aena,type="so")
mod5_aena<-occMod(model=list(psi~Hab,p~1),data=aena,type="so")
mod6_aena<-occMod(model=list(psi~Hab+Depth,p~1),data=aena,type="so")
mod7_aena<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=aena,type="so")
mod8_aena<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=aena,type="so")
mod9_aena<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=aena,type="so")
mod10_aena<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=aena,type="so")
mod11_aena<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=aena,type="so")
mod12_aena<-occMod(model=list(psi~1,p~Effort),data=aena,type="so")
mod13_aena<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=aena,type="so")
mod14_aena<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=aena,type="so")
mod15_aena<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=aena,type="so")
mod16_aena<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=aena,type="so")
mod17_aena<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=aena,type="so")
mod18_aena<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=aena,type="so")
mod19_aena<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=aena,type="so")
mod20_aena<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=aena,type="so")

aena_models<-list(mod1_aena,mod2_aena,mod3_aena,mod4_aena,mod5_aena,mod6_aena,mod7_aena,mod8_aena,mod9_aena,mod10_aena,mod11_aena,mod12_aena,mod13_aena,mod14_aena,mod15_aena,mod16_aena,mod17_aena,mod18_aena,mod19_aena,mod20_aena)
aena_results<-createAicTable(aena_models)
summary(aena_results)
capture.output(aena_results,file="mhi_aena.txt")

write.table((aena_results[["table"]]),file = "mhi_aena_AICTable.csv",sep = ",")

aena.psi.ma<-modAvg(aic.tab=aena_results,param="psi",index = 1:nrow(aena_results$table),conf = 0.95,predict = F,global_mhi)
aena.p.ma<-modAvg(aic.tab=aena_results,param="p",index = 1:nrow(aena_results$table),conf = 0.95,predict = F,global_mhi)

write.table(aena.psi.ma,file="mhi_aena_psi.csv",sep=",")
write.table(aena.p.ma,file="mhi_aena_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ALSC")
getwd()

alsc_count<-read.csv("ALSC_count.csv")

alsc_count<-data.frame(alsc_count,row.names = 1)

alsc<-createPao(data=alsc_count,unitcov=hab,survcov=obs)

is.pao(alsc)

names(alsc)
class(alsc)

alsc$unitcov
alsc$survcov

mod1_alsc<-occMod(model=list(psi~1,p~1),data=alsc,type="so")
mod2_alsc<-occMod(model=list(psi~Lat,p~1),data=alsc,type="so")
mod3_alsc<-occMod(model=list(psi~Long,p~1),data=alsc,type="so")
mod4_alsc<-occMod(model=list(psi~Lat+Long,p~1),data=alsc,type="so")
mod5_alsc<-occMod(model=list(psi~Hab,p~1),data=alsc,type="so")
mod6_alsc<-occMod(model=list(psi~Hab+Depth,p~1),data=alsc,type="so")
mod7_alsc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=alsc,type="so")
mod8_alsc<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=alsc,type="so")
mod9_alsc<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=alsc,type="so")
mod10_alsc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=alsc,type="so")
mod11_alsc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=alsc,type="so")
mod12_alsc<-occMod(model=list(psi~1,p~Effort),data=alsc,type="so")
mod13_alsc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=alsc,type="so")
mod14_alsc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=alsc,type="so")
mod15_alsc<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=alsc,type="so")
mod16_alsc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=alsc,type="so")
mod17_alsc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=alsc,type="so")
mod18_alsc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=alsc,type="so")
mod19_alsc<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=alsc,type="so")
mod20_alsc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=alsc,type="so")

alsc_models<-list(mod1_alsc,mod2_alsc,mod3_alsc,mod4_alsc,mod5_alsc,mod6_alsc,mod7_alsc,mod8_alsc,mod9_alsc,mod10_alsc,mod11_alsc,mod12_alsc,mod13_alsc,mod14_alsc,mod15_alsc,mod16_alsc,mod17_alsc,mod18_alsc,mod19_alsc,mod20_alsc)
alsc_results<-createAicTable(alsc_models)
summary(alsc_results)
capture.output(alsc_results,file="mhi_alsc.txt")

write.table((alsc_results[["table"]]),file = "mhi_alsc_AICTable.csv",sep = ",")

alsc.psi.ma<-modAvg(aic.tab=alsc_results,param="psi",index = 1:nrow(alsc_results$table),conf = 0.95,predict = F,global_mhi)
alsc.p.ma<-modAvg(aic.tab=alsc_results,param="p",index = 1:nrow(alsc_results$table),conf = 0.95,predict = F,global_mhi)

write.table(alsc.psi.ma,file="mhi_alsc_psi.csv",sep=",")
write.table(alsc.p.ma,file="mhi_alsc_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/AMBI")
getwd()

ambi_count<-read.csv("AMBI_count.csv")

ambi_count<-data.frame(ambi_count,row.names = 1)

ambi<-createPao(data=ambi_count,unitcov=hab,survcov=obs)

is.pao(ambi)

names(ambi)
class(ambi)

ambi$unitcov
ambi$survcov

mod1_ambi<-occMod(model=list(psi~1,p~1),data=ambi,type="so")
mod2_ambi<-occMod(model=list(psi~Lat,p~1),data=ambi,type="so")
mod3_ambi<-occMod(model=list(psi~Long,p~1),data=ambi,type="so")
mod4_ambi<-occMod(model=list(psi~Lat+Long,p~1),data=ambi,type="so")
mod5_ambi<-occMod(model=list(psi~Hab,p~1),data=ambi,type="so")
mod6_ambi<-occMod(model=list(psi~Hab+Depth,p~1),data=ambi,type="so")
mod7_ambi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ambi,type="so")
mod8_ambi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ambi,type="so")
mod9_ambi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ambi,type="so")
mod10_ambi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ambi,type="so")
mod11_ambi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ambi,type="so")
mod12_ambi<-occMod(model=list(psi~1,p~Effort),data=ambi,type="so")
mod13_ambi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ambi,type="so")
mod14_ambi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ambi,type="so")
mod15_ambi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ambi,type="so")
mod16_ambi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ambi,type="so")
mod17_ambi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ambi,type="so")
mod18_ambi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ambi,type="so")
mod19_ambi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ambi,type="so")
mod20_ambi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ambi,type="so")

ambi_models<-list(mod1_ambi,mod2_ambi,mod3_ambi,mod4_ambi,mod5_ambi,mod6_ambi,mod7_ambi,mod8_ambi,mod9_ambi,mod10_ambi,mod11_ambi,mod12_ambi,mod13_ambi,mod14_ambi,mod15_ambi,mod16_ambi,mod17_ambi,mod18_ambi,mod19_ambi,mod20_ambi)
ambi_results<-createAicTable(ambi_models)
summary(ambi_results)
capture.output(ambi_results,file="mhi_ambi.txt")

write.table((ambi_results[["table"]]),file = "mhi_ambi_AICTable.csv",sep = ",")

ambi.psi.ma<-modAvg(aic.tab=ambi_results,param="psi",index = 1:nrow(ambi_results$table),conf = 0.95,predict = F,global_mhi)
ambi.p.ma<-modAvg(aic.tab=ambi_results,param="p",index = 1:nrow(ambi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(ambi.psi.ma,file="mhi_ambi_psi.csv",sep=",")
write.table(ambi.p.ma,file="mhi_ambi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ANCH")
getwd()

anch_count<-read.csv("ANCH_count.csv")

anch_count<-data.frame(anch_count,row.names = 1)

anch<-createPao(data=anch_count,unitcov=hab,survcov=obs)

is.pao(anch)

names(anch)
class(anch)

anch$unitcov
anch$survcov

mod1_anch<-occMod(model=list(psi~1,p~1),data=anch,type="so")
mod2_anch<-occMod(model=list(psi~Lat,p~1),data=anch,type="so")
mod3_anch<-occMod(model=list(psi~Long,p~1),data=anch,type="so")
mod4_anch<-occMod(model=list(psi~Lat+Long,p~1),data=anch,type="so")
mod5_anch<-occMod(model=list(psi~Hab,p~1),data=anch,type="so")
mod6_anch<-occMod(model=list(psi~Hab+Depth,p~1),data=anch,type="so")
mod7_anch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=anch,type="so")
mod8_anch<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=anch,type="so")
mod9_anch<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=anch,type="so")
mod10_anch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=anch,type="so")
mod11_anch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=anch,type="so")
mod12_anch<-occMod(model=list(psi~1,p~Effort),data=anch,type="so")
mod13_anch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=anch,type="so")
mod14_anch<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=anch,type="so")
mod15_anch<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=anch,type="so")
mod16_anch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=anch,type="so")
mod17_anch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=anch,type="so")
mod18_anch<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=anch,type="so")
mod19_anch<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=anch,type="so")
mod20_anch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=anch,type="so")

anch_models<-list(mod1_anch,mod2_anch,mod3_anch,mod4_anch,mod5_anch,mod6_anch,mod7_anch,mod8_anch,mod9_anch,mod10_anch,mod11_anch,mod12_anch,mod13_anch,mod14_anch,mod15_anch,mod16_anch,mod17_anch,mod18_anch,mod19_anch,mod20_anch)
anch_results<-createAicTable(anch_models)
summary(anch_results)
capture.output(anch_results,file="mhi_anch.txt")

write.table((anch_results[["table"]]),file = "mhi_anch_AICTable.csv",sep = ",")

anch.psi.ma<-modAvg(aic.tab=anch_results,param="psi",index = 1:nrow(anch_results$table),conf = 0.95,predict = F,global_mhi)
anch.p.ma<-modAvg(aic.tab=anch_results,param="p",index = 1:nrow(anch_results$table),conf = 0.95,predict = F,global_mhi)

write.table(anch.psi.ma,file="mhi_anch_psi.csv",sep=",")
write.table(anch.p.ma,file="mhi_anch_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ANCU")
getwd()

ancu_count<-read.csv("ANCU_count.csv")

ancu_count<-data.frame(ancu_count,row.names = 1)

ancu<-createPao(data=ancu_count,unitcov=hab,survcov=obs)

is.pao(ancu)

names(ancu)
class(ancu)

ancu$unitcov
ancu$survcov

mod1_ancu<-occMod(model=list(psi~1,p~1),data=ancu,type="so")
mod2_ancu<-occMod(model=list(psi~Lat,p~1),data=ancu,type="so")
mod3_ancu<-occMod(model=list(psi~Long,p~1),data=ancu,type="so")
mod4_ancu<-occMod(model=list(psi~Lat+Long,p~1),data=ancu,type="so")
mod5_ancu<-occMod(model=list(psi~Hab,p~1),data=ancu,type="so")
mod6_ancu<-occMod(model=list(psi~Hab+Depth,p~1),data=ancu,type="so")
mod7_ancu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ancu,type="so")
mod8_ancu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ancu,type="so")
mod9_ancu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ancu,type="so")
mod10_ancu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ancu,type="so")
mod11_ancu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ancu,type="so")
mod12_ancu<-occMod(model=list(psi~1,p~Effort),data=ancu,type="so")
mod13_ancu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ancu,type="so")
mod14_ancu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ancu,type="so")
mod15_ancu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ancu,type="so")
mod16_ancu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ancu,type="so")
mod17_ancu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ancu,type="so")
mod18_ancu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ancu,type="so")
mod19_ancu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ancu,type="so")
mod20_ancu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ancu,type="so")

ancu_models<-list(mod1_ancu,mod2_ancu,mod3_ancu,mod4_ancu,mod5_ancu,mod6_ancu,mod7_ancu,mod8_ancu,mod9_ancu,mod10_ancu,mod11_ancu,mod12_ancu,mod13_ancu,mod14_ancu,mod15_ancu,mod16_ancu,mod17_ancu,mod18_ancu,mod19_ancu,mod20_ancu)
ancu_results<-createAicTable(ancu_models)
summary(ancu_results)
capture.output(ancu_results,file="mhi_ancu.txt")

write.table((ancu_results[["table"]]),file = "mhi_ancu_AICTable.csv",sep = ",")

ancu.psi.ma<-modAvg(aic.tab=ancu_results,param="psi",index = 1:nrow(ancu_results$table),conf = 0.95,predict = F,global_mhi)
ancu.p.ma<-modAvg(aic.tab=ancu_results,param="p",index = 1:nrow(ancu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(ancu.psi.ma,file="mhi_ancu_psi.csv",sep=",")
write.table(ancu.p.ma,file="mhi_ancu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ANSP")
getwd()

ansp_count<-read.csv("ANSP_count.csv")

ansp_count<-data.frame(ansp_count,row.names = 1)

ansp<-createPao(data=ansp_count,unitcov=hab,survcov=obs)

is.pao(ansp)

names(ansp)
class(ansp)

ansp$unitcov
ansp$survcov

mod1_ansp<-occMod(model=list(psi~1,p~1),data=ansp,type="so")
mod2_ansp<-occMod(model=list(psi~Lat,p~1),data=ansp,type="so")
mod3_ansp<-occMod(model=list(psi~Long,p~1),data=ansp,type="so")
mod4_ansp<-occMod(model=list(psi~Lat+Long,p~1),data=ansp,type="so")
mod5_ansp<-occMod(model=list(psi~Hab,p~1),data=ansp,type="so")
mod6_ansp<-occMod(model=list(psi~Hab+Depth,p~1),data=ansp,type="so")
mod7_ansp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ansp,type="so")
mod8_ansp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ansp,type="so")
mod9_ansp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ansp,type="so")
mod10_ansp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ansp,type="so")
mod11_ansp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ansp,type="so")
mod12_ansp<-occMod(model=list(psi~1,p~Effort),data=ansp,type="so")
mod13_ansp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ansp,type="so")
mod14_ansp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ansp,type="so")
mod15_ansp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ansp,type="so")
mod16_ansp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ansp,type="so")
mod17_ansp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ansp,type="so")
mod18_ansp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ansp,type="so")
mod19_ansp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ansp,type="so")
mod20_ansp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ansp,type="so")

ansp_models<-list(mod1_ansp,mod2_ansp,mod3_ansp,mod4_ansp,mod5_ansp,mod6_ansp,mod7_ansp,mod8_ansp,mod9_ansp,mod10_ansp,mod11_ansp,mod12_ansp,mod13_ansp,mod14_ansp,mod15_ansp,mod16_ansp,mod17_ansp,mod18_ansp,mod19_ansp,mod20_ansp)
ansp_results<-createAicTable(ansp_models)
summary(ansp_results)
capture.output(ansp_results,file="mhi_ansp.txt")

write.table((ansp_results[["table"]]),file = "mhi_ansp_AICTable.csv",sep = ",")

ansp.psi.ma<-modAvg(aic.tab=ansp_results,param="psi",index = 1:nrow(ansp_results$table),conf = 0.95,predict = F,global_mhi)
ansp.p.ma<-modAvg(aic.tab=ansp_results,param="p",index = 1:nrow(ansp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(ansp.psi.ma,file="mhi_ansp_psi.csv",sep=",")
write.table(ansp.p.ma,file="mhi_ansp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/APAR")
getwd()

apar_count<-read.csv("APAR_count.csv")

apar_count<-data.frame(apar_count,row.names = 1)

apar<-createPao(data=apar_count,unitcov=hab,survcov=obs)

is.pao(apar)

names(apar)
class(apar)

apar$unitcov
apar$survcov

mod1_apar<-occMod(model=list(psi~1,p~1),data=apar,type="so")
mod2_apar<-occMod(model=list(psi~Lat,p~1),data=apar,type="so")
mod3_apar<-occMod(model=list(psi~Long,p~1),data=apar,type="so")
mod4_apar<-occMod(model=list(psi~Lat+Long,p~1),data=apar,type="so")
mod5_apar<-occMod(model=list(psi~Hab,p~1),data=apar,type="so")
mod6_apar<-occMod(model=list(psi~Hab+Depth,p~1),data=apar,type="so")
mod7_apar<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=apar,type="so")
mod8_apar<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=apar,type="so")
mod9_apar<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=apar,type="so")
mod10_apar<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apar,type="so")
mod11_apar<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apar,type="so")
mod12_apar<-occMod(model=list(psi~1,p~Effort),data=apar,type="so")
mod13_apar<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apar,type="so")
mod14_apar<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=apar,type="so")
mod15_apar<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=apar,type="so")
mod16_apar<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apar,type="so")
mod17_apar<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=apar,type="so")
mod18_apar<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apar,type="so")
mod19_apar<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apar,type="so")
mod20_apar<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=apar,type="so")

apar_models<-list(mod1_apar,mod2_apar,mod3_apar,mod4_apar,mod5_apar,mod6_apar,mod7_apar,mod8_apar,mod9_apar,mod10_apar,mod11_apar,mod12_apar,mod13_apar,mod14_apar,mod15_apar,mod16_apar,mod17_apar,mod18_apar,mod19_apar,mod20_apar)
apar_results<-createAicTable(apar_models)
summary(apar_results)
capture.output(apar_results,file="mhi_apar.txt")

write.table((apar_results[["table"]]),file = "mhi_apar_AICTable.csv",sep = ",")

apar.psi.ma<-modAvg(aic.tab=apar_results,param="psi",index = 1:nrow(apar_results$table),conf = 0.95,predict = F,global_mhi)
apar.p.ma<-modAvg(aic.tab=apar_results,param="p",index = 1:nrow(apar_results$table),conf = 0.95,predict = F,global_mhi)

write.table(apar.psi.ma,file="mhi_apar_psi.csv",sep=",")
write.table(apar.p.ma,file="mhi_apar_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/APFU")
getwd()

apfu_count<-read.csv("APFU_count.csv")

apfu_count<-data.frame(apfu_count,row.names = 1)

apfu<-createPao(data=apfu_count,unitcov=hab,survcov=obs)

is.pao(apfu)

names(apfu)
class(apfu)

apfu$unitcov
apfu$survcov

mod1_apfu<-occMod(model=list(psi~1,p~1),data=apfu,type="so")
mod2_apfu<-occMod(model=list(psi~Lat,p~1),data=apfu,type="so")
mod3_apfu<-occMod(model=list(psi~Long,p~1),data=apfu,type="so")
mod4_apfu<-occMod(model=list(psi~Lat+Long,p~1),data=apfu,type="so")
mod5_apfu<-occMod(model=list(psi~Hab,p~1),data=apfu,type="so")
mod6_apfu<-occMod(model=list(psi~Hab+Depth,p~1),data=apfu,type="so")
mod7_apfu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=apfu,type="so")
mod8_apfu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=apfu,type="so")
mod9_apfu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=apfu,type="so")
mod10_apfu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apfu,type="so")
mod11_apfu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apfu,type="so")
mod12_apfu<-occMod(model=list(psi~1,p~Effort),data=apfu,type="so")
mod13_apfu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apfu,type="so")
mod14_apfu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=apfu,type="so")
mod15_apfu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=apfu,type="so")
mod16_apfu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apfu,type="so")
mod17_apfu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=apfu,type="so")
mod18_apfu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apfu,type="so")
mod19_apfu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apfu,type="so")
mod20_apfu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=apfu,type="so")

apfu_models<-list(mod1_apfu,mod2_apfu,mod3_apfu,mod4_apfu,mod5_apfu,mod6_apfu,mod7_apfu,mod8_apfu,mod9_apfu,mod10_apfu,mod11_apfu,mod12_apfu,mod13_apfu,mod14_apfu,mod15_apfu,mod16_apfu,mod17_apfu,mod18_apfu,mod19_apfu,mod20_apfu)
apfu_results<-createAicTable(apfu_models)
summary(apfu_results)
capture.output(apfu_results,file="mhi_apfu.txt")

write.table((apfu_results[["table"]]),file = "mhi_apfu_AICTable.csv",sep = ",")

apfu.psi.ma<-modAvg(aic.tab=apfu_results,param="psi",index = 1:nrow(apfu_results$table),conf = 0.95,predict = F,global_mhi)
apfu.p.ma<-modAvg(aic.tab=apfu_results,param="p",index = 1:nrow(apfu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(apfu.psi.ma,file="mhi_apfu_psi.csv",sep=",")
write.table(apfu.p.ma,file="mhi_apfu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/APKA")
getwd()

apka_count<-read.csv("APKA_count.csv")

apka_count<-data.frame(apka_count,row.names = 1)

apka<-createPao(data=apka_count,unitcov=hab,survcov=obs)

is.pao(apka)

names(apka)
class(apka)

apka$unitcov
apka$survcov

mod1_apka<-occMod(model=list(psi~1,p~1),data=apka,type="so")
mod2_apka<-occMod(model=list(psi~Lat,p~1),data=apka,type="so")
mod3_apka<-occMod(model=list(psi~Long,p~1),data=apka,type="so")
mod4_apka<-occMod(model=list(psi~Lat+Long,p~1),data=apka,type="so")
mod5_apka<-occMod(model=list(psi~Hab,p~1),data=apka,type="so")
mod6_apka<-occMod(model=list(psi~Hab+Depth,p~1),data=apka,type="so")
mod7_apka<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=apka,type="so")
mod8_apka<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=apka,type="so")
mod9_apka<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=apka,type="so")
mod10_apka<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apka,type="so")
mod11_apka<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apka,type="so")
mod12_apka<-occMod(model=list(psi~1,p~Effort),data=apka,type="so")
mod13_apka<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apka,type="so")
mod14_apka<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=apka,type="so")
mod15_apka<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=apka,type="so")
mod16_apka<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apka,type="so")
mod17_apka<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=apka,type="so")
mod18_apka<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apka,type="so")
mod19_apka<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apka,type="so")
mod20_apka<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=apka,type="so")

apka_models<-list(mod1_apka,mod2_apka,mod3_apka,mod4_apka,mod5_apka,mod6_apka,mod7_apka,mod8_apka,mod9_apka,mod10_apka,mod11_apka,mod12_apka,mod13_apka,mod14_apka,mod15_apka,mod16_apka,mod17_apka,mod18_apka,mod19_apka,mod20_apka)
apka_results<-createAicTable(apka_models)
summary(apka_results)
capture.output(apka_results,file="mhi_apka.txt")

write.table((apka_results[["table"]]),file = "mhi_apka_AICTable.csv",sep = ",")

apka.psi.ma<-modAvg(aic.tab=apka_results,param="psi",index = 1:nrow(apka_results$table),conf = 0.95,predict = F,global_mhi)
apka.p.ma<-modAvg(aic.tab=apka_results,param="p",index = 1:nrow(apka_results$table),conf = 0.95,predict = F,global_mhi)

write.table(apka.psi.ma,file="mhi_apka_psi.csv",sep=",")
write.table(apka.p.ma,file="mhi_apka_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/APMA")
getwd()

apma_count<-read.csv("APMA_count.csv")

apma_count<-data.frame(apma_count,row.names = 1)

apma<-createPao(data=apma_count,unitcov=hab,survcov=obs)

is.pao(apma)

names(apma)
class(apma)

apma$unitcov
apma$survcov

mod1_apma<-occMod(model=list(psi~1,p~1),data=apma,type="so")
mod2_apma<-occMod(model=list(psi~Lat,p~1),data=apma,type="so")
mod3_apma<-occMod(model=list(psi~Long,p~1),data=apma,type="so")
mod4_apma<-occMod(model=list(psi~Lat+Long,p~1),data=apma,type="so")
mod5_apma<-occMod(model=list(psi~Hab,p~1),data=apma,type="so")
mod6_apma<-occMod(model=list(psi~Hab+Depth,p~1),data=apma,type="so")
mod7_apma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=apma,type="so")
mod8_apma<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=apma,type="so")
mod9_apma<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=apma,type="so")
mod10_apma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apma,type="so")
mod11_apma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apma,type="so")
mod12_apma<-occMod(model=list(psi~1,p~Effort),data=apma,type="so")
mod13_apma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apma,type="so")
mod14_apma<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=apma,type="so")
mod15_apma<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=apma,type="so")
mod16_apma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apma,type="so")
mod17_apma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=apma,type="so")
mod18_apma<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apma,type="so")
mod19_apma<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apma,type="so")
mod20_apma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=apma,type="so")

apma_models<-list(mod1_apma,mod2_apma,mod3_apma,mod4_apma,mod5_apma,mod6_apma,mod7_apma,mod8_apma,mod9_apma,mod10_apma,mod11_apma,mod12_apma,mod13_apma,mod14_apma,mod15_apma,mod16_apma,mod17_apma,mod18_apma,mod19_apma,mod20_apma)
apma_results<-createAicTable(apma_models)
summary(apma_results)
capture.output(apma_results,file="mhi_apma.txt")

write.table((apma_results[["table"]]),file = "mhi_apma_AICTable.csv",sep = ",")

apma.psi.ma<-modAvg(aic.tab=apma_results,param="psi",index = 1:nrow(apma_results$table),conf = 0.95,predict = F,global_mhi)
apma.p.ma<-modAvg(aic.tab=apma_results,param="p",index = 1:nrow(apma_results$table),conf = 0.95,predict = F,global_mhi)

write.table(apma.psi.ma,file="mhi_apma_psi.csv",sep=",")
write.table(apma.p.ma,file="mhi_apma_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/APSP")
getwd()

apsp_count<-read.csv("APSP_count.csv")

apsp_count<-data.frame(apsp_count,row.names = 1)

apsp<-createPao(data=apsp_count,unitcov=hab,survcov=obs)

is.pao(apsp)

names(apsp)
class(apsp)

apsp$unitcov
apsp$survcov

mod1_apsp<-occMod(model=list(psi~1,p~1),data=apsp,type="so")
mod2_apsp<-occMod(model=list(psi~Lat,p~1),data=apsp,type="so")
mod3_apsp<-occMod(model=list(psi~Long,p~1),data=apsp,type="so")
mod4_apsp<-occMod(model=list(psi~Lat+Long,p~1),data=apsp,type="so")
mod5_apsp<-occMod(model=list(psi~Hab,p~1),data=apsp,type="so")
mod6_apsp<-occMod(model=list(psi~Hab+Depth,p~1),data=apsp,type="so")
mod7_apsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=apsp,type="so")
mod8_apsp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=apsp,type="so")
mod9_apsp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=apsp,type="so")
mod10_apsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apsp,type="so")
mod11_apsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apsp,type="so")
mod12_apsp<-occMod(model=list(psi~1,p~Effort),data=apsp,type="so")
mod13_apsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apsp,type="so")
mod14_apsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=apsp,type="so")
mod15_apsp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=apsp,type="so")
mod16_apsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apsp,type="so")
mod17_apsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=apsp,type="so")
mod18_apsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apsp,type="so")
mod19_apsp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apsp,type="so")
mod20_apsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=apsp,type="so")

apsp_models<-list(mod1_apsp,mod2_apsp,mod3_apsp,mod4_apsp,mod5_apsp,mod6_apsp,mod7_apsp,mod8_apsp,mod9_apsp,mod10_apsp,mod11_apsp,mod12_apsp,mod13_apsp,mod14_apsp,mod15_apsp,mod16_apsp,mod17_apsp,mod18_apsp,mod19_apsp,mod20_apsp)
apsp_results<-createAicTable(apsp_models)
summary(apsp_results)
capture.output(apsp_results,file="mhi_apsp.txt")

write.table((apsp_results[["table"]]),file = "mhi_apsp_AICTable.csv",sep = ",")

apsp.psi.ma<-modAvg(aic.tab=apsp_results,param="psi",index = 1:nrow(apsp_results$table),conf = 0.95,predict = F,global_mhi)
apsp.p.ma<-modAvg(aic.tab=apsp_results,param="p",index = 1:nrow(apsp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(apsp.psi.ma,file="mhi_apsp_psi.csv",sep=",")
write.table(apsp.p.ma,file="mhi_apsp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/APVI")
getwd()

apvi_count<-read.csv("APVI_count.csv")

apvi_count<-data.frame(apvi_count,row.names = 1)

apvi<-createPao(data=apvi_count,unitcov=hab,survcov=obs)

is.pao(apvi)

names(apvi)
class(apvi)

apvi$unitcov
apvi$survcov

mod1_apvi<-occMod(model=list(psi~1,p~1),data=apvi,type="so")
mod2_apvi<-occMod(model=list(psi~Lat,p~1),data=apvi,type="so")
mod3_apvi<-occMod(model=list(psi~Long,p~1),data=apvi,type="so")
mod4_apvi<-occMod(model=list(psi~Lat+Long,p~1),data=apvi,type="so")
mod5_apvi<-occMod(model=list(psi~Hab,p~1),data=apvi,type="so")
mod6_apvi<-occMod(model=list(psi~Hab+Depth,p~1),data=apvi,type="so")
mod7_apvi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=apvi,type="so")
mod8_apvi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=apvi,type="so")
mod9_apvi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=apvi,type="so")
mod10_apvi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apvi,type="so")
mod11_apvi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apvi,type="so")
mod12_apvi<-occMod(model=list(psi~1,p~Effort),data=apvi,type="so")
mod13_apvi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apvi,type="so")
mod14_apvi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=apvi,type="so")
mod15_apvi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=apvi,type="so")
mod16_apvi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=apvi,type="so")
mod17_apvi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=apvi,type="so")
mod18_apvi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=apvi,type="so")
mod19_apvi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=apvi,type="so")
mod20_apvi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=apvi,type="so")

apvi_models<-list(mod1_apvi,mod2_apvi,mod3_apvi,mod4_apvi,mod5_apvi,mod6_apvi,mod7_apvi,mod8_apvi,mod9_apvi,mod10_apvi,mod11_apvi,mod12_apvi,mod13_apvi,mod14_apvi,mod15_apvi,mod16_apvi,mod17_apvi,mod18_apvi,mod19_apvi,mod20_apvi)
apvi_results<-createAicTable(apvi_models)
summary(apvi_results)
capture.output(apvi_results,file="mhi_apvi.txt")

write.table((apvi_results[["table"]]),file = "mhi_apvi_AICTable.csv",sep = ",")

apvi.psi.ma<-modAvg(aic.tab=apvi_results,param="psi",index = 1:nrow(apvi_results$table),conf = 0.95,predict = F,global_mhi)
apvi.p.ma<-modAvg(aic.tab=apvi_results,param="p",index = 1:nrow(apvi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(apvi.psi.ma,file="mhi_apvi_psi.csv",sep=",")
write.table(apvi.p.ma,file="mhi_apvi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ARHI")
getwd()

arhi_count<-read.csv("ARHI_count.csv")

arhi_count<-data.frame(arhi_count,row.names = 1)

arhi<-createPao(data=arhi_count,unitcov=hab,survcov=obs)

is.pao(arhi)

names(arhi)
class(arhi)

arhi$unitcov
arhi$survcov

mod1_arhi<-occMod(model=list(psi~1,p~1),data=arhi,type="so")
mod2_arhi<-occMod(model=list(psi~Lat,p~1),data=arhi,type="so")
mod3_arhi<-occMod(model=list(psi~Long,p~1),data=arhi,type="so")
mod4_arhi<-occMod(model=list(psi~Lat+Long,p~1),data=arhi,type="so")
mod5_arhi<-occMod(model=list(psi~Hab,p~1),data=arhi,type="so")
mod6_arhi<-occMod(model=list(psi~Hab+Depth,p~1),data=arhi,type="so")
mod7_arhi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=arhi,type="so")
mod8_arhi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=arhi,type="so")
mod9_arhi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=arhi,type="so")
mod10_arhi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=arhi,type="so")
mod11_arhi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=arhi,type="so")
mod12_arhi<-occMod(model=list(psi~1,p~Effort),data=arhi,type="so")
mod13_arhi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=arhi,type="so")
mod14_arhi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=arhi,type="so")
mod15_arhi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=arhi,type="so")
mod16_arhi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=arhi,type="so")
mod17_arhi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=arhi,type="so")
mod18_arhi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=arhi,type="so")
mod19_arhi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=arhi,type="so")
mod20_arhi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=arhi,type="so")

arhi_models<-list(mod1_arhi,mod2_arhi,mod3_arhi,mod4_arhi,mod5_arhi,mod6_arhi,mod7_arhi,mod8_arhi,mod9_arhi,mod10_arhi,mod11_arhi,mod12_arhi,mod13_arhi,mod14_arhi,mod15_arhi,mod16_arhi,mod17_arhi,mod18_arhi,mod19_arhi,mod20_arhi)
arhi_results<-createAicTable(arhi_models)
summary(arhi_results)
capture.output(arhi_results,file="mhi_arhi.txt")

write.table((arhi_results[["table"]]),file = "mhi_arhi_AICTable.csv",sep = ",")

arhi.psi.ma<-modAvg(aic.tab=arhi_results,param="psi",index = 1:nrow(arhi_results$table),conf = 0.95,predict = F,global_mhi)
arhi.p.ma<-modAvg(aic.tab=arhi_results,param="p",index = 1:nrow(arhi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(arhi.psi.ma,file="mhi_arhi_psi.csv",sep=",")
write.table(arhi.p.ma,file="mhi_arhi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ARME")
getwd()

arme_count<-read.csv("ARME_count.csv")

arme_count<-data.frame(arme_count,row.names = 1)

arme<-createPao(data=arme_count,unitcov=hab,survcov=obs)

is.pao(arme)

names(arme)
class(arme)

arme$unitcov
arme$survcov

mod1_arme<-occMod(model=list(psi~1,p~1),data=arme,type="so")
mod2_arme<-occMod(model=list(psi~Lat,p~1),data=arme,type="so")
mod3_arme<-occMod(model=list(psi~Long,p~1),data=arme,type="so")
mod4_arme<-occMod(model=list(psi~Lat+Long,p~1),data=arme,type="so")
mod5_arme<-occMod(model=list(psi~Hab,p~1),data=arme,type="so")
mod6_arme<-occMod(model=list(psi~Hab+Depth,p~1),data=arme,type="so")
mod7_arme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=arme,type="so")
mod8_arme<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=arme,type="so")
mod9_arme<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=arme,type="so")
mod10_arme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=arme,type="so")
mod11_arme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=arme,type="so")
mod12_arme<-occMod(model=list(psi~1,p~Effort),data=arme,type="so")
mod13_arme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=arme,type="so")
mod14_arme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=arme,type="so")
mod15_arme<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=arme,type="so")
mod16_arme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=arme,type="so")
mod17_arme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=arme,type="so")
mod18_arme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=arme,type="so")
mod19_arme<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=arme,type="so")
mod20_arme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=arme,type="so")

arme_models<-list(mod1_arme,mod2_arme,mod3_arme,mod4_arme,mod5_arme,mod6_arme,mod7_arme,mod8_arme,mod9_arme,mod10_arme,mod11_arme,mod12_arme,mod13_arme,mod14_arme,mod15_arme,mod16_arme,mod17_arme,mod18_arme,mod19_arme,mod20_arme)
arme_results<-createAicTable(arme_models)
summary(arme_results)
capture.output(arme_results,file="mhi_arme.txt")

write.table((arme_results[["table"]]),file = "mhi_arme_AICTable.csv",sep = ",")

arme.psi.ma<-modAvg(aic.tab=arme_results,param="psi",index = 1:nrow(arme_results$table),conf = 0.95,predict = F,global_mhi)
arme.p.ma<-modAvg(aic.tab=arme_results,param="p",index = 1:nrow(arme_results$table),conf = 0.95,predict = F,global_mhi)

write.table(arme.psi.ma,file="mhi_arme_psi.csv",sep=",")
write.table(arme.p.ma,file="mhi_arme_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/AUCH")
getwd()

auch_count<-read.csv("AUCH_count.csv")

auch_count<-data.frame(auch_count,row.names = 1)

auch<-createPao(data=auch_count,unitcov=hab,survcov=obs)

is.pao(auch)

names(auch)
class(auch)

auch$unitcov
auch$survcov

mod1_auch<-occMod(model=list(psi~1,p~1),data=auch,type="so")
mod2_auch<-occMod(model=list(psi~Lat,p~1),data=auch,type="so")
mod3_auch<-occMod(model=list(psi~Long,p~1),data=auch,type="so")
mod4_auch<-occMod(model=list(psi~Lat+Long,p~1),data=auch,type="so")
mod5_auch<-occMod(model=list(psi~Hab,p~1),data=auch,type="so")
mod6_auch<-occMod(model=list(psi~Hab+Depth,p~1),data=auch,type="so")
mod7_auch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=auch,type="so")
mod8_auch<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=auch,type="so")
mod9_auch<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=auch,type="so")
mod10_auch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=auch,type="so")
mod11_auch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=auch,type="so")
mod12_auch<-occMod(model=list(psi~1,p~Effort),data=auch,type="so")
mod13_auch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=auch,type="so")
mod14_auch<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=auch,type="so")
mod15_auch<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=auch,type="so")
mod16_auch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=auch,type="so")
mod17_auch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=auch,type="so")
mod18_auch<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=auch,type="so")
mod19_auch<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=auch,type="so")
mod20_auch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=auch,type="so")

auch_models<-list(mod1_auch,mod2_auch,mod3_auch,mod4_auch,mod5_auch,mod6_auch,mod7_auch,mod8_auch,mod9_auch,mod10_auch,mod11_auch,mod12_auch,mod13_auch,mod14_auch,mod15_auch,mod16_auch,mod17_auch,mod18_auch,mod19_auch,mod20_auch)
auch_results<-createAicTable(auch_models)
summary(auch_results)
capture.output(auch_results,file="mhi_auch.txt")

write.table((auch_results[["table"]]),file = "mhi_auch_AICTable.csv",sep = ",")

auch.psi.ma<-modAvg(aic.tab=auch_results,param="psi",index = 1:nrow(auch_results$table),conf = 0.95,predict = F,global_mhi)
auch.p.ma<-modAvg(aic.tab=auch_results,param="p",index = 1:nrow(auch_results$table),conf = 0.95,predict = F,global_mhi)

write.table(auch.psi.ma,file="mhi_auch_psi.csv",sep=",")
write.table(auch.p.ma,file="mhi_auch_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/BAPO")
getwd()

bapo_count<-read.csv("BAPO_count.csv")

bapo_count<-data.frame(bapo_count,row.names = 1)

bapo<-createPao(data=bapo_count,unitcov=hab,survcov=obs)

is.pao(bapo)

names(bapo)
class(bapo)

bapo$unitcov
bapo$survcov

mod1_bapo<-occMod(model=list(psi~1,p~1),data=bapo,type="so")
mod2_bapo<-occMod(model=list(psi~Lat,p~1),data=bapo,type="so")
mod3_bapo<-occMod(model=list(psi~Long,p~1),data=bapo,type="so")
mod4_bapo<-occMod(model=list(psi~Lat+Long,p~1),data=bapo,type="so")
mod5_bapo<-occMod(model=list(psi~Hab,p~1),data=bapo,type="so")
mod6_bapo<-occMod(model=list(psi~Hab+Depth,p~1),data=bapo,type="so")
mod7_bapo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=bapo,type="so")
mod8_bapo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=bapo,type="so")
mod9_bapo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=bapo,type="so")
mod10_bapo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=bapo,type="so")
mod11_bapo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=bapo,type="so")
mod12_bapo<-occMod(model=list(psi~1,p~Effort),data=bapo,type="so")
mod13_bapo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=bapo,type="so")
mod14_bapo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=bapo,type="so")
mod15_bapo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=bapo,type="so")
mod16_bapo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=bapo,type="so")
mod17_bapo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=bapo,type="so")
mod18_bapo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=bapo,type="so")
mod19_bapo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=bapo,type="so")
mod20_bapo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=bapo,type="so")

bapo_models<-list(mod1_bapo,mod2_bapo,mod3_bapo,mod4_bapo,mod5_bapo,mod6_bapo,mod7_bapo,mod8_bapo,mod9_bapo,mod10_bapo,mod11_bapo,mod12_bapo,mod13_bapo,mod14_bapo,mod15_bapo,mod16_bapo,mod17_bapo,mod18_bapo,mod19_bapo,mod20_bapo)
bapo_results<-createAicTable(bapo_models)
summary(bapo_results)
capture.output(bapo_results,file="mhi_bapo.txt")

write.table((bapo_results[["table"]]),file = "mhi_bapo_AICTable.csv",sep = ",")

bapo.psi.ma<-modAvg(aic.tab=bapo_results,param="psi",index = 1:nrow(bapo_results$table),conf = 0.95,predict = F,global_mhi)
bapo.p.ma<-modAvg(aic.tab=bapo_results,param="p",index = 1:nrow(bapo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(bapo.psi.ma,file="mhi_bapo_psi.csv",sep=",")
write.table(bapo.p.ma,file="mhi_bapo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/BLEN")
getwd()

blen_count<-read.csv("BLEN_count.csv")

blen_count<-data.frame(blen_count,row.names = 1)

blen<-createPao(data=blen_count,unitcov=hab,survcov=obs)

is.pao(blen)

names(blen)
class(blen)

blen$unitcov
blen$survcov

mod1_blen<-occMod(model=list(psi~1,p~1),data=blen,type="so")
mod2_blen<-occMod(model=list(psi~Lat,p~1),data=blen,type="so")
mod3_blen<-occMod(model=list(psi~Long,p~1),data=blen,type="so")
mod4_blen<-occMod(model=list(psi~Lat+Long,p~1),data=blen,type="so")
mod5_blen<-occMod(model=list(psi~Hab,p~1),data=blen,type="so")
mod6_blen<-occMod(model=list(psi~Hab+Depth,p~1),data=blen,type="so")
mod7_blen<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=blen,type="so")
mod8_blen<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=blen,type="so")
mod9_blen<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=blen,type="so")
mod10_blen<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=blen,type="so")
mod11_blen<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=blen,type="so")
mod12_blen<-occMod(model=list(psi~1,p~Effort),data=blen,type="so")
mod13_blen<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=blen,type="so")
mod14_blen<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=blen,type="so")
mod15_blen<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=blen,type="so")
mod16_blen<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=blen,type="so")
mod17_blen<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=blen,type="so")
mod18_blen<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=blen,type="so")
mod19_blen<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=blen,type="so")
mod20_blen<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=blen,type="so")

blen_models<-list(mod1_blen,mod2_blen,mod3_blen,mod4_blen,mod5_blen,mod6_blen,mod7_blen,mod8_blen,mod9_blen,mod10_blen,mod11_blen,mod12_blen,mod13_blen,mod14_blen,mod15_blen,mod16_blen,mod17_blen,mod18_blen,mod19_blen,mod20_blen)
blen_results<-createAicTable(blen_models)
summary(blen_results)
capture.output(blen_results,file="mhi_blen.txt")

write.table((blen_results[["table"]]),file = "mhi_blen_AICTable.csv",sep = ",")

blen.psi.ma<-modAvg(aic.tab=blen_results,param="psi",index = 1:nrow(blen_results$table),conf = 0.95,predict = F,global_mhi)
blen.p.ma<-modAvg(aic.tab=blen_results,param="p",index = 1:nrow(blen_results$table),conf = 0.95,predict = F,global_mhi)

write.table(blen.psi.ma,file="mhi_blen_psi.csv",sep=",")
write.table(blen.p.ma,file="mhi_blen_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/BOBI")
getwd()

bobi_count<-read.csv("BOBI_count.csv")

bobi_count<-data.frame(bobi_count,row.names = 1)

bobi<-createPao(data=bobi_count,unitcov=hab,survcov=obs)

is.pao(bobi)

names(bobi)
class(bobi)

bobi$unitcov
bobi$survcov

mod1_bobi<-occMod(model=list(psi~1,p~1),data=bobi,type="so")
mod2_bobi<-occMod(model=list(psi~Lat,p~1),data=bobi,type="so")
mod3_bobi<-occMod(model=list(psi~Long,p~1),data=bobi,type="so")
mod4_bobi<-occMod(model=list(psi~Lat+Long,p~1),data=bobi,type="so")
mod5_bobi<-occMod(model=list(psi~Hab,p~1),data=bobi,type="so")
mod6_bobi<-occMod(model=list(psi~Hab+Depth,p~1),data=bobi,type="so")
mod7_bobi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=bobi,type="so")
mod8_bobi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=bobi,type="so")
mod9_bobi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=bobi,type="so")
mod10_bobi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=bobi,type="so")
mod11_bobi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=bobi,type="so")
mod12_bobi<-occMod(model=list(psi~1,p~Effort),data=bobi,type="so")
mod13_bobi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=bobi,type="so")
mod14_bobi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=bobi,type="so")
mod15_bobi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=bobi,type="so")
mod16_bobi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=bobi,type="so")
mod17_bobi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=bobi,type="so")
mod18_bobi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=bobi,type="so")
mod19_bobi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=bobi,type="so")
mod20_bobi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=bobi,type="so")

bobi_models<-list(mod1_bobi,mod2_bobi,mod3_bobi,mod4_bobi,mod5_bobi,mod6_bobi,mod7_bobi,mod8_bobi,mod9_bobi,mod10_bobi,mod11_bobi,mod12_bobi,mod13_bobi,mod14_bobi,mod15_bobi,mod16_bobi,mod17_bobi,mod18_bobi,mod19_bobi,mod20_bobi)
bobi_results<-createAicTable(bobi_models)
summary(bobi_results)
capture.output(bobi_results,file="mhi_bobi.txt")

write.table((bobi_results[["table"]]),file = "mhi_bobi_AICTable.csv",sep = ",")

bobi.psi.ma<-modAvg(aic.tab=bobi_results,param="psi",index = 1:nrow(bobi_results$table),conf = 0.95,predict = F,global_mhi)
bobi.p.ma<-modAvg(aic.tab=bobi_results,param="p",index = 1:nrow(bobi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(bobi.psi.ma,file="mhi_bobi_psi.csv",sep=",")
write.table(bobi.p.ma,file="mhi_bobi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/BOMA")
getwd()

boma_count<-read.csv("BOMA_count.csv")

boma_count<-data.frame(boma_count,row.names = 1)

boma<-createPao(data=boma_count,unitcov=hab,survcov=obs)

is.pao(boma)

names(boma)
class(boma)

boma$unitcov
boma$survcov

mod1_boma<-occMod(model=list(psi~1,p~1),data=boma,type="so")
mod2_boma<-occMod(model=list(psi~Lat,p~1),data=boma,type="so")
mod3_boma<-occMod(model=list(psi~Long,p~1),data=boma,type="so")
mod4_boma<-occMod(model=list(psi~Lat+Long,p~1),data=boma,type="so")
mod5_boma<-occMod(model=list(psi~Hab,p~1),data=boma,type="so")
mod6_boma<-occMod(model=list(psi~Hab+Depth,p~1),data=boma,type="so")
mod7_boma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=boma,type="so")
mod8_boma<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=boma,type="so")
mod9_boma<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=boma,type="so")
mod10_boma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=boma,type="so")
mod11_boma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=boma,type="so")
mod12_boma<-occMod(model=list(psi~1,p~Effort),data=boma,type="so")
mod13_boma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=boma,type="so")
mod14_boma<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=boma,type="so")
mod15_boma<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=boma,type="so")
mod16_boma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=boma,type="so")
mod17_boma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=boma,type="so")
mod18_boma<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=boma,type="so")
mod19_boma<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=boma,type="so")
mod20_boma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=boma,type="so")

boma_models<-list(mod1_boma,mod2_boma,mod3_boma,mod4_boma,mod5_boma,mod6_boma,mod7_boma,mod8_boma,mod9_boma,mod10_boma,mod11_boma,mod12_boma,mod13_boma,mod14_boma,mod15_boma,mod16_boma,mod17_boma,mod18_boma,mod19_boma,mod20_boma)
boma_results<-createAicTable(boma_models)
summary(boma_results)
capture.output(boma_results,file="mhi_boma.txt")

write.table((boma_results[["table"]]),file = "mhi_boma_AICTable.csv",sep = ",")

boma.psi.ma<-modAvg(aic.tab=boma_results,param="psi",index = 1:nrow(boma_results$table),conf = 0.95,predict = F,global_mhi)
boma.p.ma<-modAvg(aic.tab=boma_results,param="p",index = 1:nrow(boma_results$table),conf = 0.95,predict = F,global_mhi)

write.table(boma.psi.ma,file="mhi_boma_psi.csv",sep=",")
write.table(boma.p.ma,file="mhi_boma_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAAB")
getwd()

caab_count<-read.csv("CAAB_count.csv")

caab_count<-data.frame(caab_count,row.names = 1)

caab<-createPao(data=caab_count,unitcov=hab,survcov=obs)

is.pao(caab)

names(caab)
class(caab)

caab$unitcov
caab$survcov

mod1_caab<-occMod(model=list(psi~1,p~1),data=caab,type="so")
mod2_caab<-occMod(model=list(psi~Lat,p~1),data=caab,type="so")
mod3_caab<-occMod(model=list(psi~Long,p~1),data=caab,type="so")
mod4_caab<-occMod(model=list(psi~Lat+Long,p~1),data=caab,type="so")
mod5_caab<-occMod(model=list(psi~Hab,p~1),data=caab,type="so")
mod6_caab<-occMod(model=list(psi~Hab+Depth,p~1),data=caab,type="so")
mod7_caab<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caab,type="so")
mod8_caab<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caab,type="so")
mod9_caab<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caab,type="so")
mod10_caab<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caab,type="so")
mod11_caab<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caab,type="so")
mod12_caab<-occMod(model=list(psi~1,p~Effort),data=caab,type="so")
mod13_caab<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caab,type="so")
mod14_caab<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caab,type="so")
mod15_caab<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caab,type="so")
mod16_caab<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caab,type="so")
mod17_caab<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caab,type="so")
mod18_caab<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caab,type="so")
mod19_caab<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caab,type="so")
mod20_caab<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caab,type="so")

caab_models<-list(mod1_caab,mod2_caab,mod3_caab,mod4_caab,mod5_caab,mod6_caab,mod7_caab,mod8_caab,mod9_caab,mod10_caab,mod11_caab,mod12_caab,mod13_caab,mod14_caab,mod15_caab,mod16_caab,mod17_caab,mod18_caab,mod19_caab,mod20_caab)
caab_results<-createAicTable(caab_models)
summary(caab_results)
capture.output(caab_results,file="mhi_caab.txt")

write.table((caab_results[["table"]]),file = "mhi_caab_AICTable.csv",sep = ",")

caab.psi.ma<-modAvg(aic.tab=caab_results,param="psi",index = 1:nrow(caab_results$table),conf = 0.95,predict = F,global_mhi)
caab.p.ma<-modAvg(aic.tab=caab_results,param="p",index = 1:nrow(caab_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caab.psi.ma,file="mhi_caab_psi.csv",sep=",")
write.table(caab.p.ma,file="mhi_caab_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAAM")
getwd()

caam_count<-read.csv("CAAM_count.csv")

caam_count<-data.frame(caam_count,row.names = 1)

caam<-createPao(data=caam_count,unitcov=hab,survcov=obs)

is.pao(caam)

names(caam)
class(caam)

caam$unitcov
caam$survcov

mod1_caam<-occMod(model=list(psi~1,p~1),data=caam,type="so")
mod2_caam<-occMod(model=list(psi~Lat,p~1),data=caam,type="so")
mod3_caam<-occMod(model=list(psi~Long,p~1),data=caam,type="so")
mod4_caam<-occMod(model=list(psi~Lat+Long,p~1),data=caam,type="so")
mod5_caam<-occMod(model=list(psi~Hab,p~1),data=caam,type="so")
mod6_caam<-occMod(model=list(psi~Hab+Depth,p~1),data=caam,type="so")
mod7_caam<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caam,type="so")
mod8_caam<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caam,type="so")
mod9_caam<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caam,type="so")
mod10_caam<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caam,type="so")
mod11_caam<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caam,type="so")
mod12_caam<-occMod(model=list(psi~1,p~Effort),data=caam,type="so")
mod13_caam<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caam,type="so")
mod14_caam<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caam,type="so")
mod15_caam<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caam,type="so")
mod16_caam<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caam,type="so")
mod17_caam<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caam,type="so")
mod18_caam<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caam,type="so")
mod19_caam<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caam,type="so")
mod20_caam<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caam,type="so")

caam_models<-list(mod1_caam,mod2_caam,mod3_caam,mod4_caam,mod5_caam,mod6_caam,mod7_caam,mod8_caam,mod9_caam,mod10_caam,mod11_caam,mod12_caam,mod13_caam,mod14_caam,mod15_caam,mod16_caam,mod17_caam,mod18_caam,mod19_caam,mod20_caam)
caam_results<-createAicTable(caam_models)
summary(caam_results)
capture.output(caam_results,file="mhi_caam.txt")

write.table((caam_results[["table"]]),file = "mhi_caam_AICTable.csv",sep = ",")

caam.psi.ma<-modAvg(aic.tab=caam_results,param="psi",index = 1:nrow(caam_results$table),conf = 0.95,predict = F,global_mhi)
caam.p.ma<-modAvg(aic.tab=caam_results,param="p",index = 1:nrow(caam_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caam.psi.ma,file="mhi_caam_psi.csv",sep=",")
write.table(caam.p.ma,file="mhi_caam_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CACA")
getwd()

caca_count<-read.csv("CACA_count.csv")

caca_count<-data.frame(caca_count,row.names = 1)

caca<-createPao(data=caca_count,unitcov=hab,survcov=obs)

is.pao(caca)

names(caca)
class(caca)

caca$unitcov
caca$survcov

mod1_caca<-occMod(model=list(psi~1,p~1),data=caca,type="so")
mod2_caca<-occMod(model=list(psi~Lat,p~1),data=caca,type="so")
mod3_caca<-occMod(model=list(psi~Long,p~1),data=caca,type="so")
mod4_caca<-occMod(model=list(psi~Lat+Long,p~1),data=caca,type="so")
mod5_caca<-occMod(model=list(psi~Hab,p~1),data=caca,type="so")
mod6_caca<-occMod(model=list(psi~Hab+Depth,p~1),data=caca,type="so")
mod7_caca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caca,type="so")
mod8_caca<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caca,type="so")
mod9_caca<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caca,type="so")
mod10_caca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caca,type="so")
mod11_caca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caca,type="so")
mod12_caca<-occMod(model=list(psi~1,p~Effort),data=caca,type="so")
mod13_caca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caca,type="so")
mod14_caca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caca,type="so")
mod15_caca<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caca,type="so")
mod16_caca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caca,type="so")
mod17_caca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caca,type="so")
mod18_caca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caca,type="so")
mod19_caca<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caca,type="so")
mod20_caca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caca,type="so")

caca_models<-list(mod1_caca,mod2_caca,mod3_caca,mod4_caca,mod5_caca,mod6_caca,mod7_caca,mod8_caca,mod9_caca,mod10_caca,mod11_caca,mod12_caca,mod13_caca,mod14_caca,mod15_caca,mod16_caca,mod17_caca,mod18_caca,mod19_caca,mod20_caca)
caca_results<-createAicTable(caca_models)
summary(caca_results)
capture.output(caca_results,file="mhi_caca.txt")

write.table((caca_results[["table"]]),file = "mhi_caca_AICTable.csv",sep = ",")

caca.psi.ma<-modAvg(aic.tab=caca_results,param="psi",index = 1:nrow(caca_results$table),conf = 0.95,predict = F,global_mhi)
caca.p.ma<-modAvg(aic.tab=caca_results,param="p",index = 1:nrow(caca_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caca.psi.ma,file="mhi_caca_psi.csv",sep=",")
write.table(caca.p.ma,file="mhi_caca_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CACO")
getwd()

caco_count<-read.csv("CACO_count.csv")

caco_count<-data.frame(caco_count,row.names = 1)

caco<-createPao(data=caco_count,unitcov=hab,survcov=obs)

is.pao(caco)

names(caco)
class(caco)

caco$unitcov
caco$survcov

mod1_caco<-occMod(model=list(psi~1,p~1),data=caco,type="so")
mod2_caco<-occMod(model=list(psi~Lat,p~1),data=caco,type="so")
mod3_caco<-occMod(model=list(psi~Long,p~1),data=caco,type="so")
mod4_caco<-occMod(model=list(psi~Lat+Long,p~1),data=caco,type="so")
mod5_caco<-occMod(model=list(psi~Hab,p~1),data=caco,type="so")
mod6_caco<-occMod(model=list(psi~Hab+Depth,p~1),data=caco,type="so")
mod7_caco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caco,type="so")
mod8_caco<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caco,type="so")
mod9_caco<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caco,type="so")
mod10_caco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caco,type="so")
mod11_caco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caco,type="so")
mod12_caco<-occMod(model=list(psi~1,p~Effort),data=caco,type="so")
mod13_caco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caco,type="so")
mod14_caco<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caco,type="so")
mod15_caco<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caco,type="so")
mod16_caco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caco,type="so")
mod17_caco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caco,type="so")
mod18_caco<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caco,type="so")
mod19_caco<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caco,type="so")
mod20_caco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caco,type="so")

caco_models<-list(mod1_caco,mod2_caco,mod3_caco,mod4_caco,mod5_caco,mod6_caco,mod7_caco,mod8_caco,mod9_caco,mod10_caco,mod11_caco,mod12_caco,mod13_caco,mod14_caco,mod15_caco,mod16_caco,mod17_caco,mod18_caco,mod19_caco,mod20_caco)
caco_results<-createAicTable(caco_models)
summary(caco_results)
capture.output(caco_results,file="mhi_caco.txt")

write.table((caco_results[["table"]]),file = "mhi_caco_AICTable.csv",sep = ",")

caco.psi.ma<-modAvg(aic.tab=caco_results,param="psi",index = 1:nrow(caco_results$table),conf = 0.95,predict = F,global_mhi)
caco.p.ma<-modAvg(aic.tab=caco_results,param="p",index = 1:nrow(caco_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caco.psi.ma,file="mhi_caco_psi.csv",sep=",")
write.table(caco.p.ma,file="mhi_caco_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CADU")
getwd()

cadu_count<-read.csv("CADU_count.csv")

cadu_count<-data.frame(cadu_count,row.names = 1)

cadu<-createPao(data=cadu_count,unitcov=hab,survcov=obs)

is.pao(cadu)

names(cadu)
class(cadu)

cadu$unitcov
cadu$survcov

mod1_cadu<-occMod(model=list(psi~1,p~1),data=cadu,type="so")
mod2_cadu<-occMod(model=list(psi~Lat,p~1),data=cadu,type="so")
mod3_cadu<-occMod(model=list(psi~Long,p~1),data=cadu,type="so")
mod4_cadu<-occMod(model=list(psi~Lat+Long,p~1),data=cadu,type="so")
mod5_cadu<-occMod(model=list(psi~Hab,p~1),data=cadu,type="so")
mod6_cadu<-occMod(model=list(psi~Hab+Depth,p~1),data=cadu,type="so")
mod7_cadu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cadu,type="so")
mod8_cadu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cadu,type="so")
mod9_cadu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cadu,type="so")
mod10_cadu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cadu,type="so")
mod11_cadu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cadu,type="so")
mod12_cadu<-occMod(model=list(psi~1,p~Effort),data=cadu,type="so")
mod13_cadu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cadu,type="so")
mod14_cadu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cadu,type="so")
mod15_cadu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cadu,type="so")
mod16_cadu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cadu,type="so")
mod17_cadu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cadu,type="so")
mod18_cadu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cadu,type="so")
mod19_cadu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cadu,type="so")
mod20_cadu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cadu,type="so")

cadu_models<-list(mod1_cadu,mod2_cadu,mod3_cadu,mod4_cadu,mod5_cadu,mod6_cadu,mod7_cadu,mod8_cadu,mod9_cadu,mod10_cadu,mod11_cadu,mod12_cadu,mod13_cadu,mod14_cadu,mod15_cadu,mod16_cadu,mod17_cadu,mod18_cadu,mod19_cadu,mod20_cadu)
cadu_results<-createAicTable(cadu_models)
summary(cadu_results)
capture.output(cadu_results,file="mhi_cadu.txt")

write.table((cadu_results[["table"]]),file = "mhi_cadu_AICTable.csv",sep = ",")

cadu.psi.ma<-modAvg(aic.tab=cadu_results,param="psi",index = 1:nrow(cadu_results$table),conf = 0.95,predict = F,global_mhi)
cadu.p.ma<-modAvg(aic.tab=cadu_results,param="p",index = 1:nrow(cadu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cadu.psi.ma,file="mhi_cadu_psi.csv",sep=",")
write.table(cadu.p.ma,file="mhi_cadu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAEP")
getwd()

caep_count<-read.csv("CAEP_count.csv")

caep_count<-data.frame(caep_count,row.names = 1)

caep<-createPao(data=caep_count,unitcov=hab,survcov=obs)

is.pao(caep)

names(caep)
class(caep)

caep$unitcov
caep$survcov

mod1_caep<-occMod(model=list(psi~1,p~1),data=caep,type="so")
mod2_caep<-occMod(model=list(psi~Lat,p~1),data=caep,type="so")
mod3_caep<-occMod(model=list(psi~Long,p~1),data=caep,type="so")
mod4_caep<-occMod(model=list(psi~Lat+Long,p~1),data=caep,type="so")
mod5_caep<-occMod(model=list(psi~Hab,p~1),data=caep,type="so")
mod6_caep<-occMod(model=list(psi~Hab+Depth,p~1),data=caep,type="so")
mod7_caep<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caep,type="so")
mod8_caep<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caep,type="so")
mod9_caep<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caep,type="so")
mod10_caep<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caep,type="so")
mod11_caep<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caep,type="so")
mod12_caep<-occMod(model=list(psi~1,p~Effort),data=caep,type="so")
mod13_caep<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caep,type="so")
mod14_caep<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caep,type="so")
mod15_caep<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caep,type="so")
mod16_caep<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caep,type="so")
mod17_caep<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caep,type="so")
mod18_caep<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caep,type="so")
mod19_caep<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caep,type="so")
mod20_caep<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caep,type="so")

caep_models<-list(mod1_caep,mod2_caep,mod3_caep,mod4_caep,mod5_caep,mod6_caep,mod7_caep,mod8_caep,mod9_caep,mod10_caep,mod11_caep,mod12_caep,mod13_caep,mod14_caep,mod15_caep,mod16_caep,mod17_caep,mod18_caep,mod19_caep,mod20_caep)
caep_results<-createAicTable(caep_models)
summary(caep_results)
capture.output(caep_results,file="mhi_caep.txt")

write.table((caep_results[["table"]]),file = "mhi_caep_AICTable.csv",sep = ",")

caep.psi.ma<-modAvg(aic.tab=caep_results,param="psi",index = 1:nrow(caep_results$table),conf = 0.95,predict = F,global_mhi)
caep.p.ma<-modAvg(aic.tab=caep_results,param="p",index = 1:nrow(caep_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caep.psi.ma,file="mhi_caep_psi.csv",sep=",")
write.table(caep.p.ma,file="mhi_caep_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAFE")
getwd()

cafe_count<-read.csv("CAFE_count.csv")

cafe_count<-data.frame(cafe_count,row.names = 1)

cafe<-createPao(data=cafe_count,unitcov=hab,survcov=obs)

is.pao(cafe)

names(cafe)
class(cafe)

cafe$unitcov
cafe$survcov

mod1_cafe<-occMod(model=list(psi~1,p~1),data=cafe,type="so")
mod2_cafe<-occMod(model=list(psi~Lat,p~1),data=cafe,type="so")
mod3_cafe<-occMod(model=list(psi~Long,p~1),data=cafe,type="so")
mod4_cafe<-occMod(model=list(psi~Lat+Long,p~1),data=cafe,type="so")
mod5_cafe<-occMod(model=list(psi~Hab,p~1),data=cafe,type="so")
mod6_cafe<-occMod(model=list(psi~Hab+Depth,p~1),data=cafe,type="so")
mod7_cafe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cafe,type="so")
mod8_cafe<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cafe,type="so")
mod9_cafe<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cafe,type="so")
mod10_cafe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cafe,type="so")
mod11_cafe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cafe,type="so")
mod12_cafe<-occMod(model=list(psi~1,p~Effort),data=cafe,type="so")
mod13_cafe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cafe,type="so")
mod14_cafe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cafe,type="so")
mod15_cafe<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cafe,type="so")
mod16_cafe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cafe,type="so")
mod17_cafe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cafe,type="so")
mod18_cafe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cafe,type="so")
mod19_cafe<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cafe,type="so")
mod20_cafe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cafe,type="so")

cafe_models<-list(mod1_cafe,mod2_cafe,mod3_cafe,mod4_cafe,mod5_cafe,mod6_cafe,mod7_cafe,mod8_cafe,mod9_cafe,mod10_cafe,mod11_cafe,mod12_cafe,mod13_cafe,mod14_cafe,mod15_cafe,mod16_cafe,mod17_cafe,mod18_cafe,mod19_cafe,mod20_cafe)
cafe_results<-createAicTable(cafe_models)
summary(cafe_results)
capture.output(cafe_results,file="mhi_cafe.txt")

write.table((cafe_results[["table"]]),file = "mhi_cafe_AICTable.csv",sep = ",")

cafe.psi.ma<-modAvg(aic.tab=cafe_results,param="psi",index = 1:nrow(cafe_results$table),conf = 0.95,predict = F,global_mhi)
cafe.p.ma<-modAvg(aic.tab=cafe_results,param="p",index = 1:nrow(cafe_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cafe.psi.ma,file="mhi_cafe_psi.csv",sep=",")
write.table(cafe.p.ma,file="mhi_cafe_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAIG")
getwd()

caig_count<-read.csv("CAIG_count.csv")

caig_count<-data.frame(caig_count,row.names = 1)

caig<-createPao(data=caig_count,unitcov=hab,survcov=obs)

is.pao(caig)

names(caig)
class(caig)

caig$unitcov
caig$survcov

mod1_caig<-occMod(model=list(psi~1,p~1),data=caig,type="so")
mod2_caig<-occMod(model=list(psi~Lat,p~1),data=caig,type="so")
mod3_caig<-occMod(model=list(psi~Long,p~1),data=caig,type="so")
mod4_caig<-occMod(model=list(psi~Lat+Long,p~1),data=caig,type="so")
mod5_caig<-occMod(model=list(psi~Hab,p~1),data=caig,type="so")
mod6_caig<-occMod(model=list(psi~Hab+Depth,p~1),data=caig,type="so")
mod7_caig<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caig,type="so")
mod8_caig<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caig,type="so")
mod9_caig<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caig,type="so")
mod10_caig<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caig,type="so")
mod11_caig<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caig,type="so")
mod12_caig<-occMod(model=list(psi~1,p~Effort),data=caig,type="so")
mod13_caig<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caig,type="so")
mod14_caig<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caig,type="so")
mod15_caig<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caig,type="so")
mod16_caig<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caig,type="so")
mod17_caig<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caig,type="so")
mod18_caig<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caig,type="so")
mod19_caig<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caig,type="so")
mod20_caig<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caig,type="so")

caig_models<-list(mod1_caig,mod2_caig,mod3_caig,mod4_caig,mod5_caig,mod6_caig,mod7_caig,mod8_caig,mod9_caig,mod10_caig,mod11_caig,mod12_caig,mod13_caig,mod14_caig,mod15_caig,mod16_caig,mod17_caig,mod18_caig,mod19_caig,mod20_caig)
caig_results<-createAicTable(caig_models)
summary(caig_results)
capture.output(caig_results,file="mhi_caig.txt")

write.table((caig_results[["table"]]),file = "mhi_caig_AICTable.csv",sep = ",")

caig.psi.ma<-modAvg(aic.tab=caig_results,param="psi",index = 1:nrow(caig_results$table),conf = 0.95,predict = F,global_mhi)
caig.p.ma<-modAvg(aic.tab=caig_results,param="p",index = 1:nrow(caig_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caig.psi.ma,file="mhi_caig_psi.csv",sep=",")
write.table(caig.p.ma,file="mhi_caig_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAJA")
getwd()

caja_count<-read.csv("CAJA_count.csv")

caja_count<-data.frame(caja_count,row.names = 1)

caja<-createPao(data=caja_count,unitcov=hab,survcov=obs)

is.pao(caja)

names(caja)
class(caja)

caja$unitcov
caja$survcov

mod1_caja<-occMod(model=list(psi~1,p~1),data=caja,type="so")
mod2_caja<-occMod(model=list(psi~Lat,p~1),data=caja,type="so")
mod3_caja<-occMod(model=list(psi~Long,p~1),data=caja,type="so")
mod4_caja<-occMod(model=list(psi~Lat+Long,p~1),data=caja,type="so")
mod5_caja<-occMod(model=list(psi~Hab,p~1),data=caja,type="so")
mod6_caja<-occMod(model=list(psi~Hab+Depth,p~1),data=caja,type="so")
mod7_caja<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caja,type="so")
mod8_caja<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caja,type="so")
mod9_caja<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caja,type="so")
mod10_caja<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caja,type="so")
mod11_caja<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caja,type="so")
mod12_caja<-occMod(model=list(psi~1,p~Effort),data=caja,type="so")
mod13_caja<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caja,type="so")
mod14_caja<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caja,type="so")
mod15_caja<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caja,type="so")
mod16_caja<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caja,type="so")
mod17_caja<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caja,type="so")
mod18_caja<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caja,type="so")
mod19_caja<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caja,type="so")
mod20_caja<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caja,type="so")

caja_models<-list(mod1_caja,mod2_caja,mod3_caja,mod4_caja,mod5_caja,mod6_caja,mod7_caja,mod8_caja,mod9_caja,mod10_caja,mod11_caja,mod12_caja,mod13_caja,mod14_caja,mod15_caja,mod16_caja,mod17_caja,mod18_caja,mod19_caja,mod20_caja)
caja_results<-createAicTable(caja_models)
summary(caja_results)
capture.output(caja_results,file="mhi_caja.txt")

write.table((caja_results[["table"]]),file = "mhi_caja_AICTable.csv",sep = ",")

caja.psi.ma<-modAvg(aic.tab=caja_results,param="psi",index = 1:nrow(caja_results$table),conf = 0.95,predict = F,global_mhi)
caja.p.ma<-modAvg(aic.tab=caja_results,param="p",index = 1:nrow(caja_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caja.psi.ma,file="mhi_caja_psi.csv",sep=",")
write.table(caja.p.ma,file="mhi_caja_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAME")
getwd()

came_count<-read.csv("CAME_count.csv")

came_count<-data.frame(came_count,row.names = 1)

came<-createPao(data=came_count,unitcov=hab,survcov=obs)

is.pao(came)

names(came)
class(came)

came$unitcov
came$survcov

mod1_came<-occMod(model=list(psi~1,p~1),data=came,type="so")
mod2_came<-occMod(model=list(psi~Lat,p~1),data=came,type="so")
mod3_came<-occMod(model=list(psi~Long,p~1),data=came,type="so")
mod4_came<-occMod(model=list(psi~Lat+Long,p~1),data=came,type="so")
mod5_came<-occMod(model=list(psi~Hab,p~1),data=came,type="so")
mod6_came<-occMod(model=list(psi~Hab+Depth,p~1),data=came,type="so")
mod7_came<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=came,type="so")
mod8_came<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=came,type="so")
mod9_came<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=came,type="so")
mod10_came<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=came,type="so")
mod11_came<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=came,type="so")
mod12_came<-occMod(model=list(psi~1,p~Effort),data=came,type="so")
mod13_came<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=came,type="so")
mod14_came<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=came,type="so")
mod15_came<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=came,type="so")
mod16_came<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=came,type="so")
mod17_came<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=came,type="so")
mod18_came<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=came,type="so")
mod19_came<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=came,type="so")
mod20_came<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=came,type="so")

came_models<-list(mod1_came,mod2_came,mod3_came,mod4_came,mod5_came,mod6_came,mod7_came,mod8_came,mod9_came,mod10_came,mod11_came,mod12_came,mod13_came,mod14_came,mod15_came,mod16_came,mod17_came,mod18_came,mod19_came,mod20_came)
came_results<-createAicTable(came_models)
summary(came_results)
capture.output(came_results,file="mhi_came.txt")

write.table((came_results[["table"]]),file = "mhi_came_AICTable.csv",sep = ",")

came.psi.ma<-modAvg(aic.tab=came_results,param="psi",index = 1:nrow(came_results$table),conf = 0.95,predict = F,global_mhi)
came.p.ma<-modAvg(aic.tab=came_results,param="p",index = 1:nrow(came_results$table),conf = 0.95,predict = F,global_mhi)

write.table(came.psi.ma,file="mhi_came_psi.csv",sep=",")
write.table(came.p.ma,file="mhi_came_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAML")
getwd()

caml_count<-read.csv("CAML_count.csv")

caml_count<-data.frame(caml_count,row.names = 1)

caml<-createPao(data=caml_count,unitcov=hab,survcov=obs)

is.pao(caml)

names(caml)
class(caml)

caml$unitcov
caml$survcov

mod1_caml<-occMod(model=list(psi~1,p~1),data=caml,type="so")
mod2_caml<-occMod(model=list(psi~Lat,p~1),data=caml,type="so")
mod3_caml<-occMod(model=list(psi~Long,p~1),data=caml,type="so")
mod4_caml<-occMod(model=list(psi~Lat+Long,p~1),data=caml,type="so")
mod5_caml<-occMod(model=list(psi~Hab,p~1),data=caml,type="so")
mod6_caml<-occMod(model=list(psi~Hab+Depth,p~1),data=caml,type="so")
mod7_caml<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caml,type="so")
mod8_caml<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caml,type="so")
mod9_caml<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caml,type="so")
mod10_caml<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caml,type="so")
mod11_caml<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caml,type="so")
mod12_caml<-occMod(model=list(psi~1,p~Effort),data=caml,type="so")
mod13_caml<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caml,type="so")
mod14_caml<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caml,type="so")
mod15_caml<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caml,type="so")
mod16_caml<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caml,type="so")
mod17_caml<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caml,type="so")
mod18_caml<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caml,type="so")
mod19_caml<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caml,type="so")
mod20_caml<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caml,type="so")

caml_models<-list(mod1_caml,mod2_caml,mod3_caml,mod4_caml,mod5_caml,mod6_caml,mod7_caml,mod8_caml,mod9_caml,mod10_caml,mod11_caml,mod12_caml,mod13_caml,mod14_caml,mod15_caml,mod16_caml,mod17_caml,mod18_caml,mod19_caml,mod20_caml)
caml_results<-createAicTable(caml_models)
summary(caml_results)
capture.output(caml_results,file="mhi_caml.txt")

write.table((caml_results[["table"]]),file = "mhi_caml_AICTable.csv",sep = ",")

caml.psi.ma<-modAvg(aic.tab=caml_results,param="psi",index = 1:nrow(caml_results$table),conf = 0.95,predict = F,global_mhi)
caml.p.ma<-modAvg(aic.tab=caml_results,param="p",index = 1:nrow(caml_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caml.psi.ma,file="mhi_caml_psi.csv",sep=",")
write.table(caml.p.ma,file="mhi_caml_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAOR")
getwd()

caor_count<-read.csv("CAOR_count.csv")

caor_count<-data.frame(caor_count,row.names = 1)

caor<-createPao(data=caor_count,unitcov=hab,survcov=obs)

is.pao(caor)

names(caor)
class(caor)

caor$unitcov
caor$survcov

mod1_caor<-occMod(model=list(psi~1,p~1),data=caor,type="so")
mod2_caor<-occMod(model=list(psi~Lat,p~1),data=caor,type="so")
mod3_caor<-occMod(model=list(psi~Long,p~1),data=caor,type="so")
mod4_caor<-occMod(model=list(psi~Lat+Long,p~1),data=caor,type="so")
mod5_caor<-occMod(model=list(psi~Hab,p~1),data=caor,type="so")
mod6_caor<-occMod(model=list(psi~Hab+Depth,p~1),data=caor,type="so")
mod7_caor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caor,type="so")
mod8_caor<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caor,type="so")
mod9_caor<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caor,type="so")
mod10_caor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caor,type="so")
mod11_caor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caor,type="so")
mod12_caor<-occMod(model=list(psi~1,p~Effort),data=caor,type="so")
mod13_caor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caor,type="so")
mod14_caor<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caor,type="so")
mod15_caor<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caor,type="so")
mod16_caor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caor,type="so")
mod17_caor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caor,type="so")
mod18_caor<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caor,type="so")
mod19_caor<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caor,type="so")
mod20_caor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caor,type="so")

caor_models<-list(mod1_caor,mod2_caor,mod3_caor,mod4_caor,mod5_caor,mod6_caor,mod7_caor,mod8_caor,mod9_caor,mod10_caor,mod11_caor,mod12_caor,mod13_caor,mod14_caor,mod15_caor,mod16_caor,mod17_caor,mod18_caor,mod19_caor,mod20_caor)
caor_results<-createAicTable(caor_models)
summary(caor_results)
capture.output(caor_results,file="mhi_caor.txt")

write.table((caor_results[["table"]]),file = "mhi_caor_AICTable.csv",sep = ",")

caor.psi.ma<-modAvg(aic.tab=caor_results,param="psi",index = 1:nrow(caor_results$table),conf = 0.95,predict = F,global_mhi)
caor.p.ma<-modAvg(aic.tab=caor_results,param="p",index = 1:nrow(caor_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caor.psi.ma,file="mhi_caor_psi.csv",sep=",")
write.table(caor.p.ma,file="mhi_caor_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CARD")
getwd()

card_count<-read.csv("CARD_count.csv")

card_count<-data.frame(card_count,row.names = 1)

card<-createPao(data=card_count,unitcov=hab,survcov=obs)

is.pao(card)

names(card)
class(card)

card$unitcov
card$survcov

mod1_card<-occMod(model=list(psi~1,p~1),data=card,type="so")
mod2_card<-occMod(model=list(psi~Lat,p~1),data=card,type="so")
mod3_card<-occMod(model=list(psi~Long,p~1),data=card,type="so")
mod4_card<-occMod(model=list(psi~Lat+Long,p~1),data=card,type="so")
mod5_card<-occMod(model=list(psi~Hab,p~1),data=card,type="so")
mod6_card<-occMod(model=list(psi~Hab+Depth,p~1),data=card,type="so")
mod7_card<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=card,type="so")
mod8_card<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=card,type="so")
mod9_card<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=card,type="so")
mod10_card<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=card,type="so")
mod11_card<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=card,type="so")
mod12_card<-occMod(model=list(psi~1,p~Effort),data=card,type="so")
mod13_card<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=card,type="so")
mod14_card<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=card,type="so")
mod15_card<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=card,type="so")
mod16_card<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=card,type="so")
mod17_card<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=card,type="so")
mod18_card<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=card,type="so")
mod19_card<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=card,type="so")
mod20_card<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=card,type="so")

card_models<-list(mod1_card,mod2_card,mod3_card,mod4_card,mod5_card,mod6_card,mod7_card,mod8_card,mod9_card,mod10_card,mod11_card,mod12_card,mod13_card,mod14_card,mod15_card,mod16_card,mod17_card,mod18_card,mod19_card,mod20_card)
card_results<-createAicTable(card_models)
summary(card_results)
capture.output(card_results,file="mhi_card.txt")

write.table((card_results[["table"]]),file = "mhi_card_AICTable.csv",sep = ",")

card.psi.ma<-modAvg(aic.tab=card_results,param="psi",index = 1:nrow(card_results$table),conf = 0.95,predict = F,global_mhi)
card.p.ma<-modAvg(aic.tab=card_results,param="p",index = 1:nrow(card_results$table),conf = 0.95,predict = F,global_mhi)

write.table(card.psi.ma,file="mhi_card_psi.csv",sep=",")
write.table(card.p.ma,file="mhi_card_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CASA")
getwd()

casa_count<-read.csv("CASA_count.csv")

casa_count<-data.frame(casa_count,row.names = 1)

casa<-createPao(data=casa_count,unitcov=hab,survcov=obs)

is.pao(casa)

names(casa)
class(casa)

casa$unitcov
casa$survcov

mod1_casa<-occMod(model=list(psi~1,p~1),data=casa,type="so")
mod2_casa<-occMod(model=list(psi~Lat,p~1),data=casa,type="so")
mod3_casa<-occMod(model=list(psi~Long,p~1),data=casa,type="so")
mod4_casa<-occMod(model=list(psi~Lat+Long,p~1),data=casa,type="so")
mod5_casa<-occMod(model=list(psi~Hab,p~1),data=casa,type="so")
mod6_casa<-occMod(model=list(psi~Hab+Depth,p~1),data=casa,type="so")
mod7_casa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=casa,type="so")
mod8_casa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=casa,type="so")
mod9_casa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=casa,type="so")
mod10_casa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=casa,type="so")
mod11_casa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=casa,type="so")
mod12_casa<-occMod(model=list(psi~1,p~Effort),data=casa,type="so")
mod13_casa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=casa,type="so")
mod14_casa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=casa,type="so")
mod15_casa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=casa,type="so")
mod16_casa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=casa,type="so")
mod17_casa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=casa,type="so")
mod18_casa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=casa,type="so")
mod19_casa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=casa,type="so")
mod20_casa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=casa,type="so")

casa_models<-list(mod1_casa,mod2_casa,mod3_casa,mod4_casa,mod5_casa,mod6_casa,mod7_casa,mod8_casa,mod9_casa,mod10_casa,mod11_casa,mod12_casa,mod13_casa,mod14_casa,mod15_casa,mod16_casa,mod17_casa,mod18_casa,mod19_casa,mod20_casa)
casa_results<-createAicTable(casa_models)
summary(casa_results)
capture.output(casa_results,file="mhi_casa.txt")

write.table((casa_results[["table"]]),file = "mhi_casa_AICTable.csv",sep = ",")

casa.psi.ma<-modAvg(aic.tab=casa_results,param="psi",index = 1:nrow(casa_results$table),conf = 0.95,predict = F,global_mhi)
casa.p.ma<-modAvg(aic.tab=casa_results,param="p",index = 1:nrow(casa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(casa.psi.ma,file="mhi_casa_psi.csv",sep=",")
write.table(casa.p.ma,file="mhi_casa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CASO")
getwd()

caso_count<-read.csv("CASO_count.csv")

caso_count<-data.frame(caso_count,row.names = 1)

caso<-createPao(data=caso_count,unitcov=hab,survcov=obs)

is.pao(caso)

names(caso)
class(caso)

caso$unitcov
caso$survcov

mod1_caso<-occMod(model=list(psi~1,p~1),data=caso,type="so")
mod2_caso<-occMod(model=list(psi~Lat,p~1),data=caso,type="so")
mod3_caso<-occMod(model=list(psi~Long,p~1),data=caso,type="so")
mod4_caso<-occMod(model=list(psi~Lat+Long,p~1),data=caso,type="so")
mod5_caso<-occMod(model=list(psi~Hab,p~1),data=caso,type="so")
mod6_caso<-occMod(model=list(psi~Hab+Depth,p~1),data=caso,type="so")
mod7_caso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caso,type="so")
mod8_caso<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caso,type="so")
mod9_caso<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caso,type="so")
mod10_caso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caso,type="so")
mod11_caso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caso,type="so")
mod12_caso<-occMod(model=list(psi~1,p~Effort),data=caso,type="so")
mod13_caso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caso,type="so")
mod14_caso<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caso,type="so")
mod15_caso<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caso,type="so")
mod16_caso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caso,type="so")
mod17_caso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caso,type="so")
mod18_caso<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caso,type="so")
mod19_caso<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caso,type="so")
mod20_caso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caso,type="so")

caso_models<-list(mod1_caso,mod2_caso,mod3_caso,mod4_caso,mod5_caso,mod6_caso,mod7_caso,mod8_caso,mod9_caso,mod10_caso,mod11_caso,mod12_caso,mod13_caso,mod14_caso,mod15_caso,mod16_caso,mod17_caso,mod18_caso,mod19_caso,mod20_caso)
caso_results<-createAicTable(caso_models)
summary(caso_results)
capture.output(caso_results,file="mhi_caso.txt")

write.table((caso_results[["table"]]),file = "mhi_caso_AICTable.csv",sep = ",")

caso.psi.ma<-modAvg(aic.tab=caso_results,param="psi",index = 1:nrow(caso_results$table),conf = 0.95,predict = F,global_mhi)
caso.p.ma<-modAvg(aic.tab=caso_results,param="p",index = 1:nrow(caso_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caso.psi.ma,file="mhi_caso_psi.csv",sep=",")
write.table(caso.p.ma,file="mhi_caso_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CATY")
getwd()

caty_count<-read.csv("CATY_count.csv")

caty_count<-data.frame(caty_count,row.names = 1)

caty<-createPao(data=caty_count,unitcov=hab,survcov=obs)

is.pao(caty)

names(caty)
class(caty)

caty$unitcov
caty$survcov

mod1_caty<-occMod(model=list(psi~1,p~1),data=caty,type="so")
mod2_caty<-occMod(model=list(psi~Lat,p~1),data=caty,type="so")
mod3_caty<-occMod(model=list(psi~Long,p~1),data=caty,type="so")
mod4_caty<-occMod(model=list(psi~Lat+Long,p~1),data=caty,type="so")
mod5_caty<-occMod(model=list(psi~Hab,p~1),data=caty,type="so")
mod6_caty<-occMod(model=list(psi~Hab+Depth,p~1),data=caty,type="so")
mod7_caty<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caty,type="so")
mod8_caty<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caty,type="so")
mod9_caty<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caty,type="so")
mod10_caty<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caty,type="so")
mod11_caty<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caty,type="so")
mod12_caty<-occMod(model=list(psi~1,p~Effort),data=caty,type="so")
mod13_caty<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caty,type="so")
mod14_caty<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caty,type="so")
mod15_caty<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caty,type="so")
mod16_caty<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caty,type="so")
mod17_caty<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caty,type="so")
mod18_caty<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caty,type="so")
mod19_caty<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caty,type="so")
mod20_caty<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caty,type="so")

caty_models<-list(mod1_caty,mod2_caty,mod3_caty,mod4_caty,mod5_caty,mod6_caty,mod7_caty,mod8_caty,mod9_caty,mod10_caty,mod11_caty,mod12_caty,mod13_caty,mod14_caty,mod15_caty,mod16_caty,mod17_caty,mod18_caty,mod19_caty,mod20_caty)
caty_results<-createAicTable(caty_models)
summary(caty_results)
capture.output(caty_results,file="mhi_caty.txt")

write.table((caty_results[["table"]]),file = "mhi_caty_AICTable.csv",sep = ",")

caty.psi.ma<-modAvg(aic.tab=caty_results,param="psi",index = 1:nrow(caty_results$table),conf = 0.95,predict = F,global_mhi)
caty.p.ma<-modAvg(aic.tab=caty_results,param="p",index = 1:nrow(caty_results$table),conf = 0.95,predict = F,global_mhi)

write.table(caty.psi.ma,file="mhi_caty_psi.csv",sep=",")
write.table(caty.p.ma,file="mhi_caty_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAVE")
getwd()

cave_count<-read.csv("CAVE_count.csv")

cave_count<-data.frame(cave_count,row.names = 1)

cave<-createPao(data=cave_count,unitcov=hab,survcov=obs)

is.pao(cave)

names(cave)
class(cave)

cave$unitcov
cave$survcov

mod1_cave<-occMod(model=list(psi~1,p~1),data=cave,type="so")
mod2_cave<-occMod(model=list(psi~Lat,p~1),data=cave,type="so")
mod3_cave<-occMod(model=list(psi~Long,p~1),data=cave,type="so")
mod4_cave<-occMod(model=list(psi~Lat+Long,p~1),data=cave,type="so")
mod5_cave<-occMod(model=list(psi~Hab,p~1),data=cave,type="so")
mod6_cave<-occMod(model=list(psi~Hab+Depth,p~1),data=cave,type="so")
mod7_cave<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cave,type="so")
mod8_cave<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cave,type="so")
mod9_cave<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cave,type="so")
mod10_cave<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cave,type="so")
mod11_cave<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cave,type="so")
mod12_cave<-occMod(model=list(psi~1,p~Effort),data=cave,type="so")
mod13_cave<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cave,type="so")
mod14_cave<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cave,type="so")
mod15_cave<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cave,type="so")
mod16_cave<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cave,type="so")
mod17_cave<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cave,type="so")
mod18_cave<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cave,type="so")
mod19_cave<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cave,type="so")
mod20_cave<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cave,type="so")

cave_models<-list(mod1_cave,mod2_cave,mod3_cave,mod4_cave,mod5_cave,mod6_cave,mod7_cave,mod8_cave,mod9_cave,mod10_cave,mod11_cave,mod12_cave,mod13_cave,mod14_cave,mod15_cave,mod16_cave,mod17_cave,mod18_cave,mod19_cave,mod20_cave)
cave_results<-createAicTable(cave_models)
summary(cave_results)
capture.output(cave_results,file="mhi_cave.txt")

write.table((cave_results[["table"]]),file = "mhi_cave_AICTable.csv",sep = ",")

cave.psi.ma<-modAvg(aic.tab=cave_results,param="psi",index = 1:nrow(cave_results$table),conf = 0.95,predict = F,global_mhi)
cave.p.ma<-modAvg(aic.tab=cave_results,param="p",index = 1:nrow(cave_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cave.psi.ma,file="mhi_cave_psi.csv",sep=",")
write.table(cave.p.ma,file="mhi_cave_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CAZO")
getwd()

cazo_count<-read.csv("CAZO_count.csv")

cazo_count<-data.frame(cazo_count,row.names = 1)

cazo<-createPao(data=cazo_count,unitcov=hab,survcov=obs)

is.pao(cazo)

names(cazo)
class(cazo)

cazo$unitcov
cazo$survcov

mod1_cazo<-occMod(model=list(psi~1,p~1),data=cazo,type="so")
mod2_cazo<-occMod(model=list(psi~Lat,p~1),data=cazo,type="so")
mod3_cazo<-occMod(model=list(psi~Long,p~1),data=cazo,type="so")
mod4_cazo<-occMod(model=list(psi~Lat+Long,p~1),data=cazo,type="so")
mod5_cazo<-occMod(model=list(psi~Hab,p~1),data=cazo,type="so")
mod6_cazo<-occMod(model=list(psi~Hab+Depth,p~1),data=cazo,type="so")
mod7_cazo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cazo,type="so")
mod8_cazo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cazo,type="so")
mod9_cazo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cazo,type="so")
mod10_cazo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cazo,type="so")
mod11_cazo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cazo,type="so")
mod12_cazo<-occMod(model=list(psi~1,p~Effort),data=cazo,type="so")
mod13_cazo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cazo,type="so")
mod14_cazo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cazo,type="so")
mod15_cazo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cazo,type="so")
mod16_cazo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cazo,type="so")
mod17_cazo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cazo,type="so")
mod18_cazo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cazo,type="so")
mod19_cazo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cazo,type="so")
mod20_cazo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cazo,type="so")

cazo_models<-list(mod1_cazo,mod2_cazo,mod3_cazo,mod4_cazo,mod5_cazo,mod6_cazo,mod7_cazo,mod8_cazo,mod9_cazo,mod10_cazo,mod11_cazo,mod12_cazo,mod13_cazo,mod14_cazo,mod15_cazo,mod16_cazo,mod17_cazo,mod18_cazo,mod19_cazo,mod20_cazo)
cazo_results<-createAicTable(cazo_models)
summary(cazo_results)
capture.output(cazo_results,file="mhi_cazo.txt")

write.table((cazo_results[["table"]]),file = "mhi_cazo_AICTable.csv",sep = ",")

cazo.psi.ma<-modAvg(aic.tab=cazo_results,param="psi",index = 1:nrow(cazo_results$table),conf = 0.95,predict = F,global_mhi)
cazo.p.ma<-modAvg(aic.tab=cazo_results,param="p",index = 1:nrow(cazo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cazo.psi.ma,file="mhi_cazo_psi.csv",sep=",")
write.table(cazo.p.ma,file="mhi_cazo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CEAR")
getwd()

cear_count<-read.csv("CEAR_count.csv")

cear_count<-data.frame(cear_count,row.names = 1)

cear<-createPao(data=cear_count,unitcov=hab,survcov=obs)

is.pao(cear)

names(cear)
class(cear)

cear$unitcov
cear$survcov

mod1_cear<-occMod(model=list(psi~1,p~1),data=cear,type="so")
mod2_cear<-occMod(model=list(psi~Lat,p~1),data=cear,type="so")
mod3_cear<-occMod(model=list(psi~Long,p~1),data=cear,type="so")
mod4_cear<-occMod(model=list(psi~Lat+Long,p~1),data=cear,type="so")
mod5_cear<-occMod(model=list(psi~Hab,p~1),data=cear,type="so")
mod6_cear<-occMod(model=list(psi~Hab+Depth,p~1),data=cear,type="so")
mod7_cear<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cear,type="so")
mod8_cear<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cear,type="so")
mod9_cear<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cear,type="so")
mod10_cear<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cear,type="so")
mod11_cear<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cear,type="so")
mod12_cear<-occMod(model=list(psi~1,p~Effort),data=cear,type="so")
mod13_cear<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cear,type="so")
mod14_cear<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cear,type="so")
mod15_cear<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cear,type="so")
mod16_cear<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cear,type="so")
mod17_cear<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cear,type="so")
mod18_cear<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cear,type="so")
mod19_cear<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cear,type="so")
mod20_cear<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cear,type="so")

cear_models<-list(mod1_cear,mod2_cear,mod3_cear,mod4_cear,mod5_cear,mod6_cear,mod7_cear,mod8_cear,mod9_cear,mod10_cear,mod11_cear,mod12_cear,mod13_cear,mod14_cear,mod15_cear,mod16_cear,mod17_cear,mod18_cear,mod19_cear,mod20_cear)
cear_results<-createAicTable(cear_models)
summary(cear_results)
capture.output(cear_results,file="mhi_cear.txt")

write.table((cear_results[["table"]]),file = "mhi_cear_AICTable.csv",sep = ",")

cear.psi.ma<-modAvg(aic.tab=cear_results,param="psi",index = 1:nrow(cear_results$table),conf = 0.95,predict = F,global_mhi)
cear.p.ma<-modAvg(aic.tab=cear_results,param="p",index = 1:nrow(cear_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cear.psi.ma,file="mhi_cear_psi.csv",sep=",")
write.table(cear.p.ma,file="mhi_cear_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CEFI")
getwd()

cefi_count<-read.csv("CEFI_count.csv")

cefi_count<-data.frame(cefi_count,row.names = 1)

cefi<-createPao(data=cefi_count,unitcov=hab,survcov=obs)

is.pao(cefi)

names(cefi)
class(cefi)

cefi$unitcov
cefi$survcov

mod1_cefi<-occMod(model=list(psi~1,p~1),data=cefi,type="so")
mod2_cefi<-occMod(model=list(psi~Lat,p~1),data=cefi,type="so")
mod3_cefi<-occMod(model=list(psi~Long,p~1),data=cefi,type="so")
mod4_cefi<-occMod(model=list(psi~Lat+Long,p~1),data=cefi,type="so")
mod5_cefi<-occMod(model=list(psi~Hab,p~1),data=cefi,type="so")
mod6_cefi<-occMod(model=list(psi~Hab+Depth,p~1),data=cefi,type="so")
mod7_cefi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cefi,type="so")
mod8_cefi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cefi,type="so")
mod9_cefi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cefi,type="so")
mod10_cefi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cefi,type="so")
mod11_cefi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cefi,type="so")
mod12_cefi<-occMod(model=list(psi~1,p~Effort),data=cefi,type="so")
mod13_cefi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cefi,type="so")
mod14_cefi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cefi,type="so")
mod15_cefi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cefi,type="so")
mod16_cefi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cefi,type="so")
mod17_cefi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cefi,type="so")
mod18_cefi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cefi,type="so")
mod19_cefi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cefi,type="so")
mod20_cefi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cefi,type="so")

cefi_models<-list(mod1_cefi,mod2_cefi,mod3_cefi,mod4_cefi,mod5_cefi,mod6_cefi,mod7_cefi,mod8_cefi,mod9_cefi,mod10_cefi,mod11_cefi,mod12_cefi,mod13_cefi,mod14_cefi,mod15_cefi,mod16_cefi,mod17_cefi,mod18_cefi,mod19_cefi,mod20_cefi)
cefi_results<-createAicTable(cefi_models)
summary(cefi_results)
capture.output(cefi_results,file="mhi_cefi.txt")

write.table((cefi_results[["table"]]),file = "mhi_cefi_AICTable.csv",sep = ",")

cefi.psi.ma<-modAvg(aic.tab=cefi_results,param="psi",index = 1:nrow(cefi_results$table),conf = 0.95,predict = F,global_mhi)
cefi.p.ma<-modAvg(aic.tab=cefi_results,param="p",index = 1:nrow(cefi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cefi.psi.ma,file="mhi_cefi_psi.csv",sep=",")
write.table(cefi.p.ma,file="mhi_cefi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CELO")
getwd()

celo_count<-read.csv("CELO_count.csv")

celo_count<-data.frame(celo_count,row.names = 1)

celo<-createPao(data=celo_count,unitcov=hab,survcov=obs)

is.pao(celo)

names(celo)
class(celo)

celo$unitcov
celo$survcov

mod1_celo<-occMod(model=list(psi~1,p~1),data=celo,type="so")
mod2_celo<-occMod(model=list(psi~Lat,p~1),data=celo,type="so")
mod3_celo<-occMod(model=list(psi~Long,p~1),data=celo,type="so")
mod4_celo<-occMod(model=list(psi~Lat+Long,p~1),data=celo,type="so")
mod5_celo<-occMod(model=list(psi~Hab,p~1),data=celo,type="so")
mod6_celo<-occMod(model=list(psi~Hab+Depth,p~1),data=celo,type="so")
mod7_celo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=celo,type="so")
mod8_celo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=celo,type="so")
mod9_celo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=celo,type="so")
mod10_celo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=celo,type="so")
mod11_celo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=celo,type="so")
mod12_celo<-occMod(model=list(psi~1,p~Effort),data=celo,type="so")
mod13_celo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=celo,type="so")
mod14_celo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=celo,type="so")
mod15_celo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=celo,type="so")
mod16_celo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=celo,type="so")
mod17_celo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=celo,type="so")
mod18_celo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=celo,type="so")
mod19_celo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=celo,type="so")
mod20_celo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=celo,type="so")

celo_models<-list(mod1_celo,mod2_celo,mod3_celo,mod4_celo,mod5_celo,mod6_celo,mod7_celo,mod8_celo,mod9_celo,mod10_celo,mod11_celo,mod12_celo,mod13_celo,mod14_celo,mod15_celo,mod16_celo,mod17_celo,mod18_celo,mod19_celo,mod20_celo)
celo_results<-createAicTable(celo_models)
summary(celo_results)
capture.output(celo_results,file="mhi_celo.txt")

write.table((celo_results[["table"]]),file = "mhi_celo_AICTable.csv",sep = ",")

celo.psi.ma<-modAvg(aic.tab=celo_results,param="psi",index = 1:nrow(celo_results$table),conf = 0.95,predict = F,global_mhi)
celo.p.ma<-modAvg(aic.tab=celo_results,param="p",index = 1:nrow(celo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(celo.psi.ma,file="mhi_celo_psi.csv",sep=",")
write.table(celo.p.ma,file="mhi_celo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CEPO")
getwd()

cepo_count<-read.csv("CEPO_count.csv")

cepo_count<-data.frame(cepo_count,row.names = 1)

cepo<-createPao(data=cepo_count,unitcov=hab,survcov=obs)

is.pao(cepo)

names(cepo)
class(cepo)

cepo$unitcov
cepo$survcov

mod1_cepo<-occMod(model=list(psi~1,p~1),data=cepo,type="so")
mod2_cepo<-occMod(model=list(psi~Lat,p~1),data=cepo,type="so")
mod3_cepo<-occMod(model=list(psi~Long,p~1),data=cepo,type="so")
mod4_cepo<-occMod(model=list(psi~Lat+Long,p~1),data=cepo,type="so")
mod5_cepo<-occMod(model=list(psi~Hab,p~1),data=cepo,type="so")
mod6_cepo<-occMod(model=list(psi~Hab+Depth,p~1),data=cepo,type="so")
mod7_cepo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cepo,type="so")
mod8_cepo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cepo,type="so")
mod9_cepo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cepo,type="so")
mod10_cepo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cepo,type="so")
mod11_cepo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cepo,type="so")
mod12_cepo<-occMod(model=list(psi~1,p~Effort),data=cepo,type="so")
mod13_cepo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cepo,type="so")
mod14_cepo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cepo,type="so")
mod15_cepo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cepo,type="so")
mod16_cepo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cepo,type="so")
mod17_cepo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cepo,type="so")
mod18_cepo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cepo,type="so")
mod19_cepo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cepo,type="so")
mod20_cepo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cepo,type="so")

cepo_models<-list(mod1_cepo,mod2_cepo,mod3_cepo,mod4_cepo,mod5_cepo,mod6_cepo,mod7_cepo,mod8_cepo,mod9_cepo,mod10_cepo,mod11_cepo,mod12_cepo,mod13_cepo,mod14_cepo,mod15_cepo,mod16_cepo,mod17_cepo,mod18_cepo,mod19_cepo,mod20_cepo)
cepo_results<-createAicTable(cepo_models)
summary(cepo_results)
capture.output(cepo_results,file="mhi_cepo.txt")

write.table((cepo_results[["table"]]),file = "mhi_cepo_AICTable.csv",sep = ",")

cepo.psi.ma<-modAvg(aic.tab=cepo_results,param="psi",index = 1:nrow(cepo_results$table),conf = 0.95,predict = F,global_mhi)
cepo.p.ma<-modAvg(aic.tab=cepo_results,param="p",index = 1:nrow(cepo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cepo.psi.ma,file="mhi_cepo_psi.csv",sep=",")
write.table(cepo.p.ma,file="mhi_cepo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHAC")
getwd()

chac_count<-read.csv("CHAC_count.csv")

chac_count<-data.frame(chac_count,row.names = 1)

chac<-createPao(data=chac_count,unitcov=hab,survcov=obs)

is.pao(chac)

names(chac)
class(chac)

chac$unitcov
chac$survcov

mod1_chac<-occMod(model=list(psi~1,p~1),data=chac,type="so")
mod2_chac<-occMod(model=list(psi~Lat,p~1),data=chac,type="so")
mod3_chac<-occMod(model=list(psi~Long,p~1),data=chac,type="so")
mod4_chac<-occMod(model=list(psi~Lat+Long,p~1),data=chac,type="so")
mod5_chac<-occMod(model=list(psi~Hab,p~1),data=chac,type="so")
mod6_chac<-occMod(model=list(psi~Hab+Depth,p~1),data=chac,type="so")
mod7_chac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chac,type="so")
mod8_chac<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chac,type="so")
mod9_chac<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chac,type="so")
mod10_chac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chac,type="so")
mod11_chac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chac,type="so")
mod12_chac<-occMod(model=list(psi~1,p~Effort),data=chac,type="so")
mod13_chac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chac,type="so")
mod14_chac<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chac,type="so")
mod15_chac<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chac,type="so")
mod16_chac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chac,type="so")
mod17_chac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chac,type="so")
mod18_chac<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chac,type="so")
mod19_chac<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chac,type="so")
mod20_chac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chac,type="so")

chac_models<-list(mod1_chac,mod2_chac,mod3_chac,mod4_chac,mod5_chac,mod6_chac,mod7_chac,mod8_chac,mod9_chac,mod10_chac,mod11_chac,mod12_chac,mod13_chac,mod14_chac,mod15_chac,mod16_chac,mod17_chac,mod18_chac,mod19_chac,mod20_chac)
chac_results<-createAicTable(chac_models)
summary(chac_results)
capture.output(chac_results,file="mhi_chac.txt")

write.table((chac_results[["table"]]),file = "mhi_chac_AICTable.csv",sep = ",")

chac.psi.ma<-modAvg(aic.tab=chac_results,param="psi",index = 1:nrow(chac_results$table),conf = 0.95,predict = F,global_mhi)
chac.p.ma<-modAvg(aic.tab=chac_results,param="p",index = 1:nrow(chac_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chac.psi.ma,file="mhi_chac_psi.csv",sep=",")
write.table(chac.p.ma,file="mhi_chac_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHAG")
getwd()

chag_count<-read.csv("CHAG_count.csv")

chag_count<-data.frame(chag_count,row.names = 1)

chag<-createPao(data=chag_count,unitcov=hab,survcov=obs)

is.pao(chag)

names(chag)
class(chag)

chag$unitcov
chag$survcov

mod1_chag<-occMod(model=list(psi~1,p~1),data=chag,type="so")
mod2_chag<-occMod(model=list(psi~Lat,p~1),data=chag,type="so")
mod3_chag<-occMod(model=list(psi~Long,p~1),data=chag,type="so")
mod4_chag<-occMod(model=list(psi~Lat+Long,p~1),data=chag,type="so")
mod5_chag<-occMod(model=list(psi~Hab,p~1),data=chag,type="so")
mod6_chag<-occMod(model=list(psi~Hab+Depth,p~1),data=chag,type="so")
mod7_chag<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chag,type="so")
mod8_chag<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chag,type="so")
mod9_chag<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chag,type="so")
mod10_chag<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chag,type="so")
mod11_chag<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chag,type="so")
mod12_chag<-occMod(model=list(psi~1,p~Effort),data=chag,type="so")
mod13_chag<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chag,type="so")
mod14_chag<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chag,type="so")
mod15_chag<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chag,type="so")
mod16_chag<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chag,type="so")
mod17_chag<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chag,type="so")
mod18_chag<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chag,type="so")
mod19_chag<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chag,type="so")
mod20_chag<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chag,type="so")

chag_models<-list(mod1_chag,mod2_chag,mod3_chag,mod4_chag,mod5_chag,mod6_chag,mod7_chag,mod8_chag,mod9_chag,mod10_chag,mod11_chag,mod12_chag,mod13_chag,mod14_chag,mod15_chag,mod16_chag,mod17_chag,mod18_chag,mod19_chag,mod20_chag)
chag_results<-createAicTable(chag_models)
summary(chag_results)
capture.output(chag_results,file="mhi_chag.txt")

write.table((chag_results[["table"]]),file = "mhi_chag_AICTable.csv",sep = ",")

chag.psi.ma<-modAvg(aic.tab=chag_results,param="psi",index = 1:nrow(chag_results$table),conf = 0.95,predict = F,global_mhi)
chag.p.ma<-modAvg(aic.tab=chag_results,param="p",index = 1:nrow(chag_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chag.psi.ma,file="mhi_chag_psi.csv",sep=",")
write.table(chag.p.ma,file="mhi_chag_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHAU")
getwd()

chau_count<-read.csv("CHAU_count.csv")

chau_count<-data.frame(chau_count,row.names = 1)

chau<-createPao(data=chau_count,unitcov=hab,survcov=obs)

is.pao(chau)

names(chau)
class(chau)

chau$unitcov
chau$survcov

mod1_chau<-occMod(model=list(psi~1,p~1),data=chau,type="so")
mod2_chau<-occMod(model=list(psi~Lat,p~1),data=chau,type="so")
mod3_chau<-occMod(model=list(psi~Long,p~1),data=chau,type="so")
mod4_chau<-occMod(model=list(psi~Lat+Long,p~1),data=chau,type="so")
mod5_chau<-occMod(model=list(psi~Hab,p~1),data=chau,type="so")
mod6_chau<-occMod(model=list(psi~Hab+Depth,p~1),data=chau,type="so")
mod7_chau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chau,type="so")
mod8_chau<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chau,type="so")
mod9_chau<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chau,type="so")
mod10_chau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chau,type="so")
mod11_chau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chau,type="so")
mod12_chau<-occMod(model=list(psi~1,p~Effort),data=chau,type="so")
mod13_chau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chau,type="so")
mod14_chau<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chau,type="so")
mod15_chau<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chau,type="so")
mod16_chau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chau,type="so")
mod17_chau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chau,type="so")
mod18_chau<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chau,type="so")
mod19_chau<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chau,type="so")
mod20_chau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chau,type="so")

chau_models<-list(mod1_chau,mod2_chau,mod3_chau,mod4_chau,mod5_chau,mod6_chau,mod7_chau,mod8_chau,mod9_chau,mod10_chau,mod11_chau,mod12_chau,mod13_chau,mod14_chau,mod15_chau,mod16_chau,mod17_chau,mod18_chau,mod19_chau,mod20_chau)
chau_results<-createAicTable(chau_models)
summary(chau_results)
capture.output(chau_results,file="mhi_chau.txt")

write.table((chau_results[["table"]]),file = "mhi_chau_AICTable.csv",sep = ",")

chau.psi.ma<-modAvg(aic.tab=chau_results,param="psi",index = 1:nrow(chau_results$table),conf = 0.95,predict = F,global_mhi)
chau.p.ma<-modAvg(aic.tab=chau_results,param="p",index = 1:nrow(chau_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chau.psi.ma,file="mhi_chau_psi.csv",sep=",")
write.table(chau.p.ma,file="mhi_chau_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHCH")
getwd()

chch_count<-read.csv("CHCH_count.csv")

chch_count<-data.frame(chch_count,row.names = 1)

chch<-createPao(data=chch_count,unitcov=hab,survcov=obs)

is.pao(chch)

names(chch)
class(chch)

chch$unitcov
chch$survcov

mod1_chch<-occMod(model=list(psi~1,p~1),data=chch,type="so")
mod2_chch<-occMod(model=list(psi~Lat,p~1),data=chch,type="so")
mod3_chch<-occMod(model=list(psi~Long,p~1),data=chch,type="so")
mod4_chch<-occMod(model=list(psi~Lat+Long,p~1),data=chch,type="so")
mod5_chch<-occMod(model=list(psi~Hab,p~1),data=chch,type="so")
mod6_chch<-occMod(model=list(psi~Hab+Depth,p~1),data=chch,type="so")
mod7_chch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chch,type="so")
mod8_chch<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chch,type="so")
mod9_chch<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chch,type="so")
mod10_chch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chch,type="so")
mod11_chch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chch,type="so")
mod12_chch<-occMod(model=list(psi~1,p~Effort),data=chch,type="so")
mod13_chch<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chch,type="so")
mod14_chch<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chch,type="so")
mod15_chch<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chch,type="so")
mod16_chch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chch,type="so")
mod17_chch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chch,type="so")
mod18_chch<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chch,type="so")
mod19_chch<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chch,type="so")
mod20_chch<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chch,type="so")

chch_models<-list(mod1_chch,mod2_chch,mod3_chch,mod4_chch,mod5_chch,mod6_chch,mod7_chch,mod8_chch,mod9_chch,mod10_chch,mod11_chch,mod12_chch,mod13_chch,mod14_chch,mod15_chch,mod16_chch,mod17_chch,mod18_chch,mod19_chch,mod20_chch)
chch_results<-createAicTable(chch_models)
summary(chch_results)
capture.output(chch_results,file="mhi_chch.txt")

write.table((chch_results[["table"]]),file = "mhi_chch_AICTable.csv",sep = ",")

chch.psi.ma<-modAvg(aic.tab=chch_results,param="psi",index = 1:nrow(chch_results$table),conf = 0.95,predict = F,global_mhi)
chch.p.ma<-modAvg(aic.tab=chch_results,param="p",index = 1:nrow(chch_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chch.psi.ma,file="mhi_chch_psi.csv",sep=",")
write.table(chch.p.ma,file="mhi_chch_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHCI")
getwd()

chci_count<-read.csv("CHCI_count.csv")

chci_count<-data.frame(chci_count,row.names = 1)

chci<-createPao(data=chci_count,unitcov=hab,survcov=obs)

is.pao(chci)

names(chci)
class(chci)

chci$unitcov
chci$survcov

mod1_chci<-occMod(model=list(psi~1,p~1),data=chci,type="so")
mod2_chci<-occMod(model=list(psi~Lat,p~1),data=chci,type="so")
mod3_chci<-occMod(model=list(psi~Long,p~1),data=chci,type="so")
mod4_chci<-occMod(model=list(psi~Lat+Long,p~1),data=chci,type="so")
mod5_chci<-occMod(model=list(psi~Hab,p~1),data=chci,type="so")
mod6_chci<-occMod(model=list(psi~Hab+Depth,p~1),data=chci,type="so")
mod7_chci<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chci,type="so")
mod8_chci<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chci,type="so")
mod9_chci<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chci,type="so")
mod10_chci<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chci,type="so")
mod11_chci<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chci,type="so")
mod12_chci<-occMod(model=list(psi~1,p~Effort),data=chci,type="so")
mod13_chci<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chci,type="so")
mod14_chci<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chci,type="so")
mod15_chci<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chci,type="so")
mod16_chci<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chci,type="so")
mod17_chci<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chci,type="so")
mod18_chci<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chci,type="so")
mod19_chci<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chci,type="so")
mod20_chci<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chci,type="so")

chci_models<-list(mod1_chci,mod2_chci,mod3_chci,mod4_chci,mod5_chci,mod6_chci,mod7_chci,mod8_chci,mod9_chci,mod10_chci,mod11_chci,mod12_chci,mod13_chci,mod14_chci,mod15_chci,mod16_chci,mod17_chci,mod18_chci,mod19_chci,mod20_chci)
chci_results<-createAicTable(chci_models)
summary(chci_results)
capture.output(chci_results,file="mhi_chci.txt")

write.table((chci_results[["table"]]),file = "mhi_chci_AICTable.csv",sep = ",")

chci.psi.ma<-modAvg(aic.tab=chci_results,param="psi",index = 1:nrow(chci_results$table),conf = 0.95,predict = F,global_mhi)
chci.p.ma<-modAvg(aic.tab=chci_results,param="p",index = 1:nrow(chci_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chci.psi.ma,file="mhi_chci_psi.csv",sep=",")
write.table(chci.p.ma,file="mhi_chci_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHEP")
getwd()

chep_count<-read.csv("CHEP_count.csv")

chep_count<-data.frame(chep_count,row.names = 1)

chep<-createPao(data=chep_count,unitcov=hab,survcov=obs)

is.pao(chep)

names(chep)
class(chep)

chep$unitcov
chep$survcov

mod1_chep<-occMod(model=list(psi~1,p~1),data=chep,type="so")
mod2_chep<-occMod(model=list(psi~Lat,p~1),data=chep,type="so")
mod3_chep<-occMod(model=list(psi~Long,p~1),data=chep,type="so")
mod4_chep<-occMod(model=list(psi~Lat+Long,p~1),data=chep,type="so")
mod5_chep<-occMod(model=list(psi~Hab,p~1),data=chep,type="so")
mod6_chep<-occMod(model=list(psi~Hab+Depth,p~1),data=chep,type="so")
mod7_chep<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chep,type="so")
mod8_chep<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chep,type="so")
mod9_chep<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chep,type="so")
mod10_chep<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chep,type="so")
mod11_chep<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chep,type="so")
mod12_chep<-occMod(model=list(psi~1,p~Effort),data=chep,type="so")
mod13_chep<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chep,type="so")
mod14_chep<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chep,type="so")
mod15_chep<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chep,type="so")
mod16_chep<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chep,type="so")
mod17_chep<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chep,type="so")
mod18_chep<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chep,type="so")
mod19_chep<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chep,type="so")
mod20_chep<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chep,type="so")

chep_models<-list(mod1_chep,mod2_chep,mod3_chep,mod4_chep,mod5_chep,mod6_chep,mod7_chep,mod8_chep,mod9_chep,mod10_chep,mod11_chep,mod12_chep,mod13_chep,mod14_chep,mod15_chep,mod16_chep,mod17_chep,mod18_chep,mod19_chep,mod20_chep)
chep_results<-createAicTable(chep_models)
summary(chep_results)
capture.output(chep_results,file="mhi_chep.txt")

write.table((chep_results[["table"]]),file = "mhi_chep_AICTable.csv",sep = ",")

chep.psi.ma<-modAvg(aic.tab=chep_results,param="psi",index = 1:nrow(chep_results$table),conf = 0.95,predict = F,global_mhi)
chep.p.ma<-modAvg(aic.tab=chep_results,param="p",index = 1:nrow(chep_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chep.psi.ma,file="mhi_chep_psi.csv",sep=",")
write.table(chep.p.ma,file="mhi_chep_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHFR")
getwd()

chfr_count<-read.csv("CHFR_count.csv")

chfr_count<-data.frame(chfr_count,row.names = 1)

chfr<-createPao(data=chfr_count,unitcov=hab,survcov=obs)

is.pao(chfr)

names(chfr)
class(chfr)

chfr$unitcov
chfr$survcov

mod1_chfr<-occMod(model=list(psi~1,p~1),data=chfr,type="so")
mod2_chfr<-occMod(model=list(psi~Lat,p~1),data=chfr,type="so")
mod3_chfr<-occMod(model=list(psi~Long,p~1),data=chfr,type="so")
mod4_chfr<-occMod(model=list(psi~Lat+Long,p~1),data=chfr,type="so")
mod5_chfr<-occMod(model=list(psi~Hab,p~1),data=chfr,type="so")
mod6_chfr<-occMod(model=list(psi~Hab+Depth,p~1),data=chfr,type="so")
mod7_chfr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chfr,type="so")
mod8_chfr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chfr,type="so")
mod9_chfr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chfr,type="so")
mod10_chfr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chfr,type="so")
mod11_chfr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chfr,type="so")
mod12_chfr<-occMod(model=list(psi~1,p~Effort),data=chfr,type="so")
mod13_chfr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chfr,type="so")
mod14_chfr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chfr,type="so")
mod15_chfr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chfr,type="so")
mod16_chfr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chfr,type="so")
mod17_chfr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chfr,type="so")
mod18_chfr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chfr,type="so")
mod19_chfr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chfr,type="so")
mod20_chfr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chfr,type="so")

chfr_models<-list(mod1_chfr,mod2_chfr,mod3_chfr,mod4_chfr,mod5_chfr,mod6_chfr,mod7_chfr,mod8_chfr,mod9_chfr,mod10_chfr,mod11_chfr,mod12_chfr,mod13_chfr,mod14_chfr,mod15_chfr,mod16_chfr,mod17_chfr,mod18_chfr,mod19_chfr,mod20_chfr)
chfr_results<-createAicTable(chfr_models)
summary(chfr_results)
capture.output(chfr_results,file="mhi_chfr.txt")

write.table((chfr_results[["table"]]),file = "mhi_chfr_AICTable.csv",sep = ",")

chfr.psi.ma<-modAvg(aic.tab=chfr_results,param="psi",index = 1:nrow(chfr_results$table),conf = 0.95,predict = F,global_mhi)
chfr.p.ma<-modAvg(aic.tab=chfr_results,param="p",index = 1:nrow(chfr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chfr.psi.ma,file="mhi_chfr_psi.csv",sep=",")
write.table(chfr.p.ma,file="mhi_chfr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHHA")
getwd()

chha_count<-read.csv("CHHA_count.csv")

chha_count<-data.frame(chha_count,row.names = 1)

chha<-createPao(data=chha_count,unitcov=hab,survcov=obs)

is.pao(chha)

names(chha)
class(chha)

chha$unitcov
chha$survcov

mod1_chha<-occMod(model=list(psi~1,p~1),data=chha,type="so")
mod2_chha<-occMod(model=list(psi~Lat,p~1),data=chha,type="so")
mod3_chha<-occMod(model=list(psi~Long,p~1),data=chha,type="so")
mod4_chha<-occMod(model=list(psi~Lat+Long,p~1),data=chha,type="so")
mod5_chha<-occMod(model=list(psi~Hab,p~1),data=chha,type="so")
mod6_chha<-occMod(model=list(psi~Hab+Depth,p~1),data=chha,type="so")
mod7_chha<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chha,type="so")
mod8_chha<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chha,type="so")
mod9_chha<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chha,type="so")
mod10_chha<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chha,type="so")
mod11_chha<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chha,type="so")
mod12_chha<-occMod(model=list(psi~1,p~Effort),data=chha,type="so")
mod13_chha<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chha,type="so")
mod14_chha<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chha,type="so")
mod15_chha<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chha,type="so")
mod16_chha<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chha,type="so")
mod17_chha<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chha,type="so")
mod18_chha<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chha,type="so")
mod19_chha<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chha,type="so")
mod20_chha<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chha,type="so")

chha_models<-list(mod1_chha,mod2_chha,mod3_chha,mod4_chha,mod5_chha,mod6_chha,mod7_chha,mod8_chha,mod9_chha,mod10_chha,mod11_chha,mod12_chha,mod13_chha,mod14_chha,mod15_chha,mod16_chha,mod17_chha,mod18_chha,mod19_chha,mod20_chha)
chha_results<-createAicTable(chha_models)
summary(chha_results)
capture.output(chha_results,file="mhi_chha.txt")

write.table((chha_results[["table"]]),file = "mhi_chha_AICTable.csv",sep = ",")

chha.psi.ma<-modAvg(aic.tab=chha_results,param="psi",index = 1:nrow(chha_results$table),conf = 0.95,predict = F,global_mhi)
chha.p.ma<-modAvg(aic.tab=chha_results,param="p",index = 1:nrow(chha_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chha.psi.ma,file="mhi_chha_psi.csv",sep=",")
write.table(chha.p.ma,file="mhi_chha_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHIN")
getwd()

chin_count<-read.csv("CHIN_count.csv")

chin_count<-data.frame(chin_count,row.names = 1)

chin<-createPao(data=chin_count,unitcov=hab,survcov=obs)

is.pao(chin)

names(chin)
class(chin)

chin$unitcov
chin$survcov

mod1_chin<-occMod(model=list(psi~1,p~1),data=chin,type="so")
mod2_chin<-occMod(model=list(psi~Lat,p~1),data=chin,type="so")
mod3_chin<-occMod(model=list(psi~Long,p~1),data=chin,type="so")
mod4_chin<-occMod(model=list(psi~Lat+Long,p~1),data=chin,type="so")
mod5_chin<-occMod(model=list(psi~Hab,p~1),data=chin,type="so")
mod6_chin<-occMod(model=list(psi~Hab+Depth,p~1),data=chin,type="so")
mod7_chin<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chin,type="so")
mod8_chin<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chin,type="so")
mod9_chin<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chin,type="so")
mod10_chin<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chin,type="so")
mod11_chin<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chin,type="so")
mod12_chin<-occMod(model=list(psi~1,p~Effort),data=chin,type="so")
mod13_chin<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chin,type="so")
mod14_chin<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chin,type="so")
mod15_chin<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chin,type="so")
mod16_chin<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chin,type="so")
mod17_chin<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chin,type="so")
mod18_chin<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chin,type="so")
mod19_chin<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chin,type="so")
mod20_chin<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chin,type="so")

chin_models<-list(mod1_chin,mod2_chin,mod3_chin,mod4_chin,mod5_chin,mod6_chin,mod7_chin,mod8_chin,mod9_chin,mod10_chin,mod11_chin,mod12_chin,mod13_chin,mod14_chin,mod15_chin,mod16_chin,mod17_chin,mod18_chin,mod19_chin,mod20_chin)
chin_results<-createAicTable(chin_models)
summary(chin_results)
capture.output(chin_results,file="mhi_chin.txt")

write.table((chin_results[["table"]]),file = "mhi_chin_AICTable.csv",sep = ",")

chin.psi.ma<-modAvg(aic.tab=chin_results,param="psi",index = 1:nrow(chin_results$table),conf = 0.95,predict = F,global_mhi)
chin.p.ma<-modAvg(aic.tab=chin_results,param="p",index = 1:nrow(chin_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chin.psi.ma,file="mhi_chin_psi.csv",sep=",")
write.table(chin.p.ma,file="mhi_chin_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHKL")
getwd()

chkl_count<-read.csv("CHKL_count.csv")

chkl_count<-data.frame(chkl_count,row.names = 1)

chkl<-createPao(data=chkl_count,unitcov=hab,survcov=obs)

is.pao(chkl)

names(chkl)
class(chkl)

chkl$unitcov
chkl$survcov

mod1_chkl<-occMod(model=list(psi~1,p~1),data=chkl,type="so")
mod2_chkl<-occMod(model=list(psi~Lat,p~1),data=chkl,type="so")
mod3_chkl<-occMod(model=list(psi~Long,p~1),data=chkl,type="so")
mod4_chkl<-occMod(model=list(psi~Lat+Long,p~1),data=chkl,type="so")
mod5_chkl<-occMod(model=list(psi~Hab,p~1),data=chkl,type="so")
mod6_chkl<-occMod(model=list(psi~Hab+Depth,p~1),data=chkl,type="so")
mod7_chkl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chkl,type="so")
mod8_chkl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chkl,type="so")
mod9_chkl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chkl,type="so")
mod10_chkl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chkl,type="so")
mod11_chkl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chkl,type="so")
mod12_chkl<-occMod(model=list(psi~1,p~Effort),data=chkl,type="so")
mod13_chkl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chkl,type="so")
mod14_chkl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chkl,type="so")
mod15_chkl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chkl,type="so")
mod16_chkl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chkl,type="so")
mod17_chkl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chkl,type="so")
mod18_chkl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chkl,type="so")
mod19_chkl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chkl,type="so")
mod20_chkl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chkl,type="so")

chkl_models<-list(mod1_chkl,mod2_chkl,mod3_chkl,mod4_chkl,mod5_chkl,mod6_chkl,mod7_chkl,mod8_chkl,mod9_chkl,mod10_chkl,mod11_chkl,mod12_chkl,mod13_chkl,mod14_chkl,mod15_chkl,mod16_chkl,mod17_chkl,mod18_chkl,mod19_chkl,mod20_chkl)
chkl_results<-createAicTable(chkl_models)
summary(chkl_results)
capture.output(chkl_results,file="mhi_chkl.txt")

write.table((chkl_results[["table"]]),file = "mhi_chkl_AICTable.csv",sep = ",")

chkl.psi.ma<-modAvg(aic.tab=chkl_results,param="psi",index = 1:nrow(chkl_results$table),conf = 0.95,predict = F,global_mhi)
chkl.p.ma<-modAvg(aic.tab=chkl_results,param="p",index = 1:nrow(chkl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chkl.psi.ma,file="mhi_chkl_psi.csv",sep=",")
write.table(chkl.p.ma,file="mhi_chkl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHLC")
getwd()

chlc_count<-read.csv("CHLC_count.csv")

chlc_count<-data.frame(chlc_count,row.names = 1)

chlc<-createPao(data=chlc_count,unitcov=hab,survcov=obs)

is.pao(chlc)

names(chlc)
class(chlc)

chlc$unitcov
chlc$survcov

mod1_chlc<-occMod(model=list(psi~1,p~1),data=chlc,type="so")
mod2_chlc<-occMod(model=list(psi~Lat,p~1),data=chlc,type="so")
mod3_chlc<-occMod(model=list(psi~Long,p~1),data=chlc,type="so")
mod4_chlc<-occMod(model=list(psi~Lat+Long,p~1),data=chlc,type="so")
mod5_chlc<-occMod(model=list(psi~Hab,p~1),data=chlc,type="so")
mod6_chlc<-occMod(model=list(psi~Hab+Depth,p~1),data=chlc,type="so")
mod7_chlc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chlc,type="so")
mod8_chlc<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chlc,type="so")
mod9_chlc<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chlc,type="so")
mod10_chlc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chlc,type="so")
mod11_chlc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chlc,type="so")
mod12_chlc<-occMod(model=list(psi~1,p~Effort),data=chlc,type="so")
mod13_chlc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chlc,type="so")
mod14_chlc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chlc,type="so")
mod15_chlc<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chlc,type="so")
mod16_chlc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chlc,type="so")
mod17_chlc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chlc,type="so")
mod18_chlc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chlc,type="so")
mod19_chlc<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chlc,type="so")
mod20_chlc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chlc,type="so")

chlc_models<-list(mod1_chlc,mod2_chlc,mod3_chlc,mod4_chlc,mod5_chlc,mod6_chlc,mod7_chlc,mod8_chlc,mod9_chlc,mod10_chlc,mod11_chlc,mod12_chlc,mod13_chlc,mod14_chlc,mod15_chlc,mod16_chlc,mod17_chlc,mod18_chlc,mod19_chlc,mod20_chlc)
chlc_results<-createAicTable(chlc_models)
summary(chlc_results)
capture.output(chlc_results,file="mhi_chlc.txt")

write.table((chlc_results[["table"]]),file = "mhi_chlc_AICTable.csv",sep = ",")

chlc.psi.ma<-modAvg(aic.tab=chlc_results,param="psi",index = 1:nrow(chlc_results$table),conf = 0.95,predict = F,global_mhi)
chlc.p.ma<-modAvg(aic.tab=chlc_results,param="p",index = 1:nrow(chlc_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chlc.psi.ma,file="mhi_chlc_psi.csv",sep=",")
write.table(chlc.p.ma,file="mhi_chlc_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHLI")
getwd()

chli_count<-read.csv("CHLI_count.csv")

chli_count<-data.frame(chli_count,row.names = 1)

chli<-createPao(data=chli_count,unitcov=hab,survcov=obs)

is.pao(chli)

names(chli)
class(chli)

chli$unitcov
chli$survcov

mod1_chli<-occMod(model=list(psi~1,p~1),data=chli,type="so")
mod2_chli<-occMod(model=list(psi~Lat,p~1),data=chli,type="so")
mod3_chli<-occMod(model=list(psi~Long,p~1),data=chli,type="so")
mod4_chli<-occMod(model=list(psi~Lat+Long,p~1),data=chli,type="so")
mod5_chli<-occMod(model=list(psi~Hab,p~1),data=chli,type="so")
mod6_chli<-occMod(model=list(psi~Hab+Depth,p~1),data=chli,type="so")
mod7_chli<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chli,type="so")
mod8_chli<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chli,type="so")
mod9_chli<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chli,type="so")
mod10_chli<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chli,type="so")
mod11_chli<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chli,type="so")
mod12_chli<-occMod(model=list(psi~1,p~Effort),data=chli,type="so")
mod13_chli<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chli,type="so")
mod14_chli<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chli,type="so")
mod15_chli<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chli,type="so")
mod16_chli<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chli,type="so")
mod17_chli<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chli,type="so")
mod18_chli<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chli,type="so")
mod19_chli<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chli,type="so")
mod20_chli<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chli,type="so")

chli_models<-list(mod1_chli,mod2_chli,mod3_chli,mod4_chli,mod5_chli,mod6_chli,mod7_chli,mod8_chli,mod9_chli,mod10_chli,mod11_chli,mod12_chli,mod13_chli,mod14_chli,mod15_chli,mod16_chli,mod17_chli,mod18_chli,mod19_chli,mod20_chli)
chli_results<-createAicTable(chli_models)
summary(chli_results)
capture.output(chli_results,file="mhi_chli.txt")

write.table((chli_results[["table"]]),file = "mhi_chli_AICTable.csv",sep = ",")

chli.psi.ma<-modAvg(aic.tab=chli_results,param="psi",index = 1:nrow(chli_results$table),conf = 0.95,predict = F,global_mhi)
chli.p.ma<-modAvg(aic.tab=chli_results,param="p",index = 1:nrow(chli_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chli.psi.ma,file="mhi_chli_psi.csv",sep=",")
write.table(chli.p.ma,file="mhi_chli_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHLT")
getwd()

chlt_count<-read.csv("CHLT_count.csv")

chlt_count<-data.frame(chlt_count,row.names = 1)

chlt<-createPao(data=chlt_count,unitcov=hab,survcov=obs)

is.pao(chlt)

names(chlt)
class(chlt)

chlt$unitcov
chlt$survcov

mod1_chlt<-occMod(model=list(psi~1,p~1),data=chlt,type="so")
mod2_chlt<-occMod(model=list(psi~Lat,p~1),data=chlt,type="so")
mod3_chlt<-occMod(model=list(psi~Long,p~1),data=chlt,type="so")
mod4_chlt<-occMod(model=list(psi~Lat+Long,p~1),data=chlt,type="so")
mod5_chlt<-occMod(model=list(psi~Hab,p~1),data=chlt,type="so")
mod6_chlt<-occMod(model=list(psi~Hab+Depth,p~1),data=chlt,type="so")
mod7_chlt<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chlt,type="so")
mod8_chlt<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chlt,type="so")
mod9_chlt<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chlt,type="so")
mod10_chlt<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chlt,type="so")
mod11_chlt<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chlt,type="so")
mod12_chlt<-occMod(model=list(psi~1,p~Effort),data=chlt,type="so")
mod13_chlt<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chlt,type="so")
mod14_chlt<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chlt,type="so")
mod15_chlt<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chlt,type="so")
mod16_chlt<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chlt,type="so")
mod17_chlt<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chlt,type="so")
mod18_chlt<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chlt,type="so")
mod19_chlt<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chlt,type="so")
mod20_chlt<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chlt,type="so")

chlt_models<-list(mod1_chlt,mod2_chlt,mod3_chlt,mod4_chlt,mod5_chlt,mod6_chlt,mod7_chlt,mod8_chlt,mod9_chlt,mod10_chlt,mod11_chlt,mod12_chlt,mod13_chlt,mod14_chlt,mod15_chlt,mod16_chlt,mod17_chlt,mod18_chlt,mod19_chlt,mod20_chlt)
chlt_results<-createAicTable(chlt_models)
summary(chlt_results)
capture.output(chlt_results,file="mhi_chlt.txt")

write.table((chlt_results[["table"]]),file = "mhi_chlt_AICTable.csv",sep = ",")

chlt.psi.ma<-modAvg(aic.tab=chlt_results,param="psi",index = 1:nrow(chlt_results$table),conf = 0.95,predict = F,global_mhi)
chlt.p.ma<-modAvg(aic.tab=chlt_results,param="p",index = 1:nrow(chlt_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chlt.psi.ma,file="mhi_chlt_psi.csv",sep=",")
write.table(chlt.p.ma,file="mhi_chlt_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHLU")
getwd()

chlu_count<-read.csv("CHLU_count.csv")

chlu_count<-data.frame(chlu_count,row.names = 1)

chlu<-createPao(data=chlu_count,unitcov=hab,survcov=obs)

is.pao(chlu)

names(chlu)
class(chlu)

chlu$unitcov
chlu$survcov

mod1_chlu<-occMod(model=list(psi~1,p~1),data=chlu,type="so")
mod2_chlu<-occMod(model=list(psi~Lat,p~1),data=chlu,type="so")
mod3_chlu<-occMod(model=list(psi~Long,p~1),data=chlu,type="so")
mod4_chlu<-occMod(model=list(psi~Lat+Long,p~1),data=chlu,type="so")
mod5_chlu<-occMod(model=list(psi~Hab,p~1),data=chlu,type="so")
mod6_chlu<-occMod(model=list(psi~Hab+Depth,p~1),data=chlu,type="so")
mod7_chlu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chlu,type="so")
mod8_chlu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chlu,type="so")
mod9_chlu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chlu,type="so")
mod10_chlu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chlu,type="so")
mod11_chlu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chlu,type="so")
mod12_chlu<-occMod(model=list(psi~1,p~Effort),data=chlu,type="so")
mod13_chlu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chlu,type="so")
mod14_chlu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chlu,type="so")
mod15_chlu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chlu,type="so")
mod16_chlu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chlu,type="so")
mod17_chlu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chlu,type="so")
mod18_chlu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chlu,type="so")
mod19_chlu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chlu,type="so")
mod20_chlu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chlu,type="so")

chlu_models<-list(mod1_chlu,mod2_chlu,mod3_chlu,mod4_chlu,mod5_chlu,mod6_chlu,mod7_chlu,mod8_chlu,mod9_chlu,mod10_chlu,mod11_chlu,mod12_chlu,mod13_chlu,mod14_chlu,mod15_chlu,mod16_chlu,mod17_chlu,mod18_chlu,mod19_chlu,mod20_chlu)
chlu_results<-createAicTable(chlu_models)
summary(chlu_results)
capture.output(chlu_results,file="mhi_chlu.txt")

write.table((chlu_results[["table"]]),file = "mhi_chlu_AICTable.csv",sep = ",")

chlu.psi.ma<-modAvg(aic.tab=chlu_results,param="psi",index = 1:nrow(chlu_results$table),conf = 0.95,predict = F,global_mhi)
chlu.p.ma<-modAvg(aic.tab=chlu_results,param="p",index = 1:nrow(chlu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chlu.psi.ma,file="mhi_chlu_psi.csv",sep=",")
write.table(chlu.p.ma,file="mhi_chlu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHME")
getwd()

chme_count<-read.csv("CHME_count.csv")

chme_count<-data.frame(chme_count,row.names = 1)

chme<-createPao(data=chme_count,unitcov=hab,survcov=obs)

is.pao(chme)

names(chme)
class(chme)

chme$unitcov
chme$survcov

mod1_chme<-occMod(model=list(psi~1,p~1),data=chme,type="so")
mod2_chme<-occMod(model=list(psi~Lat,p~1),data=chme,type="so")
mod3_chme<-occMod(model=list(psi~Long,p~1),data=chme,type="so")
mod4_chme<-occMod(model=list(psi~Lat+Long,p~1),data=chme,type="so")
mod5_chme<-occMod(model=list(psi~Hab,p~1),data=chme,type="so")
mod6_chme<-occMod(model=list(psi~Hab+Depth,p~1),data=chme,type="so")
mod7_chme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chme,type="so")
mod8_chme<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chme,type="so")
mod9_chme<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chme,type="so")
mod10_chme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chme,type="so")
mod11_chme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chme,type="so")
mod12_chme<-occMod(model=list(psi~1,p~Effort),data=chme,type="so")
mod13_chme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chme,type="so")
mod14_chme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chme,type="so")
mod15_chme<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chme,type="so")
mod16_chme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chme,type="so")
mod17_chme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chme,type="so")
mod18_chme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chme,type="so")
mod19_chme<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chme,type="so")
mod20_chme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chme,type="so")

chme_models<-list(mod1_chme,mod2_chme,mod3_chme,mod4_chme,mod5_chme,mod6_chme,mod7_chme,mod8_chme,mod9_chme,mod10_chme,mod11_chme,mod12_chme,mod13_chme,mod14_chme,mod15_chme,mod16_chme,mod17_chme,mod18_chme,mod19_chme,mod20_chme)
chme_results<-createAicTable(chme_models)
summary(chme_results)
capture.output(chme_results,file="mhi_chme.txt")

write.table((chme_results[["table"]]),file = "mhi_chme_AICTable.csv",sep = ",")

chme.psi.ma<-modAvg(aic.tab=chme_results,param="psi",index = 1:nrow(chme_results$table),conf = 0.95,predict = F,global_mhi)
chme.p.ma<-modAvg(aic.tab=chme_results,param="p",index = 1:nrow(chme_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chme.psi.ma,file="mhi_chme_psi.csv",sep=",")
write.table(chme.p.ma,file="mhi_chme_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHMI")
getwd()

chmi_count<-read.csv("CHMI_count.csv")

chmi_count<-data.frame(chmi_count,row.names = 1)

chmi<-createPao(data=chmi_count,unitcov=hab,survcov=obs)

is.pao(chmi)

names(chmi)
class(chmi)

chmi$unitcov
chmi$survcov

mod1_chmi<-occMod(model=list(psi~1,p~1),data=chmi,type="so")
mod2_chmi<-occMod(model=list(psi~Lat,p~1),data=chmi,type="so")
mod3_chmi<-occMod(model=list(psi~Long,p~1),data=chmi,type="so")
mod4_chmi<-occMod(model=list(psi~Lat+Long,p~1),data=chmi,type="so")
mod5_chmi<-occMod(model=list(psi~Hab,p~1),data=chmi,type="so")
mod6_chmi<-occMod(model=list(psi~Hab+Depth,p~1),data=chmi,type="so")
mod7_chmi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chmi,type="so")
mod8_chmi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chmi,type="so")
mod9_chmi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chmi,type="so")
mod10_chmi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chmi,type="so")
mod11_chmi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chmi,type="so")
mod12_chmi<-occMod(model=list(psi~1,p~Effort),data=chmi,type="so")
mod13_chmi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chmi,type="so")
mod14_chmi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chmi,type="so")
mod15_chmi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chmi,type="so")
mod16_chmi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chmi,type="so")
mod17_chmi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chmi,type="so")
mod18_chmi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chmi,type="so")
mod19_chmi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chmi,type="so")
mod20_chmi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chmi,type="so")

chmi_models<-list(mod1_chmi,mod2_chmi,mod3_chmi,mod4_chmi,mod5_chmi,mod6_chmi,mod7_chmi,mod8_chmi,mod9_chmi,mod10_chmi,mod11_chmi,mod12_chmi,mod13_chmi,mod14_chmi,mod15_chmi,mod16_chmi,mod17_chmi,mod18_chmi,mod19_chmi,mod20_chmi)
chmi_results<-createAicTable(chmi_models)
summary(chmi_results)
capture.output(chmi_results,file="mhi_chmi.txt")

write.table((chmi_results[["table"]]),file = "mhi_chmi_AICTable.csv",sep = ",")

chmi.psi.ma<-modAvg(aic.tab=chmi_results,param="psi",index = 1:nrow(chmi_results$table),conf = 0.95,predict = F,global_mhi)
chmi.p.ma<-modAvg(aic.tab=chmi_results,param="p",index = 1:nrow(chmi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chmi.psi.ma,file="mhi_chmi_psi.csv",sep=",")
write.table(chmi.p.ma,file="mhi_chmi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHMU")
getwd()

chmu_count<-read.csv("CHMU_count.csv")

chmu_count<-data.frame(chmu_count,row.names = 1)

chmu<-createPao(data=chmu_count,unitcov=hab,survcov=obs)

is.pao(chmu)

names(chmu)
class(chmu)

chmu$unitcov
chmu$survcov

mod1_chmu<-occMod(model=list(psi~1,p~1),data=chmu,type="so")
mod2_chmu<-occMod(model=list(psi~Lat,p~1),data=chmu,type="so")
mod3_chmu<-occMod(model=list(psi~Long,p~1),data=chmu,type="so")
mod4_chmu<-occMod(model=list(psi~Lat+Long,p~1),data=chmu,type="so")
mod5_chmu<-occMod(model=list(psi~Hab,p~1),data=chmu,type="so")
mod6_chmu<-occMod(model=list(psi~Hab+Depth,p~1),data=chmu,type="so")
mod7_chmu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chmu,type="so")
mod8_chmu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chmu,type="so")
mod9_chmu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chmu,type="so")
mod10_chmu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chmu,type="so")
mod11_chmu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chmu,type="so")
mod12_chmu<-occMod(model=list(psi~1,p~Effort),data=chmu,type="so")
mod13_chmu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chmu,type="so")
mod14_chmu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chmu,type="so")
mod15_chmu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chmu,type="so")
mod16_chmu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chmu,type="so")
mod17_chmu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chmu,type="so")
mod18_chmu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chmu,type="so")
mod19_chmu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chmu,type="so")
mod20_chmu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chmu,type="so")

chmu_models<-list(mod1_chmu,mod2_chmu,mod3_chmu,mod4_chmu,mod5_chmu,mod6_chmu,mod7_chmu,mod8_chmu,mod9_chmu,mod10_chmu,mod11_chmu,mod12_chmu,mod13_chmu,mod14_chmu,mod15_chmu,mod16_chmu,mod17_chmu,mod18_chmu,mod19_chmu,mod20_chmu)
chmu_results<-createAicTable(chmu_models)
summary(chmu_results)
capture.output(chmu_results,file="mhi_chmu.txt")

write.table((chmu_results[["table"]]),file = "mhi_chmu_AICTable.csv",sep = ",")

chmu.psi.ma<-modAvg(aic.tab=chmu_results,param="psi",index = 1:nrow(chmu_results$table),conf = 0.95,predict = F,global_mhi)
chmu.p.ma<-modAvg(aic.tab=chmu_results,param="p",index = 1:nrow(chmu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chmu.psi.ma,file="mhi_chmu_psi.csv",sep=",")
write.table(chmu.p.ma,file="mhi_chmu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHOR")
getwd()

chor_count<-read.csv("CHOR_count.csv")

chor_count<-data.frame(chor_count,row.names = 1)

chor<-createPao(data=chor_count,unitcov=hab,survcov=obs)

is.pao(chor)

names(chor)
class(chor)

chor$unitcov
chor$survcov

mod1_chor<-occMod(model=list(psi~1,p~1),data=chor,type="so")
mod2_chor<-occMod(model=list(psi~Lat,p~1),data=chor,type="so")
mod3_chor<-occMod(model=list(psi~Long,p~1),data=chor,type="so")
mod4_chor<-occMod(model=list(psi~Lat+Long,p~1),data=chor,type="so")
mod5_chor<-occMod(model=list(psi~Hab,p~1),data=chor,type="so")
mod6_chor<-occMod(model=list(psi~Hab+Depth,p~1),data=chor,type="so")
mod7_chor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chor,type="so")
mod8_chor<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chor,type="so")
mod9_chor<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chor,type="so")
mod10_chor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chor,type="so")
mod11_chor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chor,type="so")
mod12_chor<-occMod(model=list(psi~1,p~Effort),data=chor,type="so")
mod13_chor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chor,type="so")
mod14_chor<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chor,type="so")
mod15_chor<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chor,type="so")
mod16_chor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chor,type="so")
mod17_chor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chor,type="so")
mod18_chor<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chor,type="so")
mod19_chor<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chor,type="so")
mod20_chor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chor,type="so")

chor_models<-list(mod1_chor,mod2_chor,mod3_chor,mod4_chor,mod5_chor,mod6_chor,mod7_chor,mod8_chor,mod9_chor,mod10_chor,mod11_chor,mod12_chor,mod13_chor,mod14_chor,mod15_chor,mod16_chor,mod17_chor,mod18_chor,mod19_chor,mod20_chor)
chor_results<-createAicTable(chor_models)
summary(chor_results)
capture.output(chor_results,file="mhi_chor.txt")

write.table((chor_results[["table"]]),file = "mhi_chor_AICTable.csv",sep = ",")

chor.psi.ma<-modAvg(aic.tab=chor_results,param="psi",index = 1:nrow(chor_results$table),conf = 0.95,predict = F,global_mhi)
chor.p.ma<-modAvg(aic.tab=chor_results,param="p",index = 1:nrow(chor_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chor.psi.ma,file="mhi_chor_psi.csv",sep=",")
write.table(chor.p.ma,file="mhi_chor_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHOV")
getwd()

chov_count<-read.csv("CHOV_count.csv")

chov_count<-data.frame(chov_count,row.names = 1)

chov<-createPao(data=chov_count,unitcov=hab,survcov=obs)

is.pao(chov)

names(chov)
class(chov)

chov$unitcov
chov$survcov

mod1_chov<-occMod(model=list(psi~1,p~1),data=chov,type="so")
mod2_chov<-occMod(model=list(psi~Lat,p~1),data=chov,type="so")
mod3_chov<-occMod(model=list(psi~Long,p~1),data=chov,type="so")
mod4_chov<-occMod(model=list(psi~Lat+Long,p~1),data=chov,type="so")
mod5_chov<-occMod(model=list(psi~Hab,p~1),data=chov,type="so")
mod6_chov<-occMod(model=list(psi~Hab+Depth,p~1),data=chov,type="so")
mod7_chov<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chov,type="so")
mod8_chov<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chov,type="so")
mod9_chov<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chov,type="so")
mod10_chov<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chov,type="so")
mod11_chov<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chov,type="so")
mod12_chov<-occMod(model=list(psi~1,p~Effort),data=chov,type="so")
mod13_chov<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chov,type="so")
mod14_chov<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chov,type="so")
mod15_chov<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chov,type="so")
mod16_chov<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chov,type="so")
mod17_chov<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chov,type="so")
mod18_chov<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chov,type="so")
mod19_chov<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chov,type="so")
mod20_chov<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chov,type="so")

chov_models<-list(mod1_chov,mod2_chov,mod3_chov,mod4_chov,mod5_chov,mod6_chov,mod7_chov,mod8_chov,mod9_chov,mod10_chov,mod11_chov,mod12_chov,mod13_chov,mod14_chov,mod15_chov,mod16_chov,mod17_chov,mod18_chov,mod19_chov,mod20_chov)
chov_results<-createAicTable(chov_models)
summary(chov_results)
capture.output(chov_results,file="mhi_chov.txt")

write.table((chov_results[["table"]]),file = "mhi_chov_AICTable.csv",sep = ",")

chov.psi.ma<-modAvg(aic.tab=chov_results,param="psi",index = 1:nrow(chov_results$table),conf = 0.95,predict = F,global_mhi)
chov.p.ma<-modAvg(aic.tab=chov_results,param="p",index = 1:nrow(chov_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chov.psi.ma,file="mhi_chov_psi.csv",sep=",")
write.table(chov.p.ma,file="mhi_chov_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHPE")
getwd()

chpe_count<-read.csv("CHPE_count.csv")

chpe_count<-data.frame(chpe_count,row.names = 1)

chpe<-createPao(data=chpe_count,unitcov=hab,survcov=obs)

is.pao(chpe)

names(chpe)
class(chpe)

chpe$unitcov
chpe$survcov

mod1_chpe<-occMod(model=list(psi~1,p~1),data=chpe,type="so")
mod2_chpe<-occMod(model=list(psi~Lat,p~1),data=chpe,type="so")
mod3_chpe<-occMod(model=list(psi~Long,p~1),data=chpe,type="so")
mod4_chpe<-occMod(model=list(psi~Lat+Long,p~1),data=chpe,type="so")
mod5_chpe<-occMod(model=list(psi~Hab,p~1),data=chpe,type="so")
mod6_chpe<-occMod(model=list(psi~Hab+Depth,p~1),data=chpe,type="so")
mod7_chpe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chpe,type="so")
mod8_chpe<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chpe,type="so")
mod9_chpe<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chpe,type="so")
mod10_chpe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chpe,type="so")
mod11_chpe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chpe,type="so")
mod12_chpe<-occMod(model=list(psi~1,p~Effort),data=chpe,type="so")
mod13_chpe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chpe,type="so")
mod14_chpe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chpe,type="so")
mod15_chpe<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chpe,type="so")
mod16_chpe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chpe,type="so")
mod17_chpe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chpe,type="so")
mod18_chpe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chpe,type="so")
mod19_chpe<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chpe,type="so")
mod20_chpe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chpe,type="so")

chpe_models<-list(mod1_chpe,mod2_chpe,mod3_chpe,mod4_chpe,mod5_chpe,mod6_chpe,mod7_chpe,mod8_chpe,mod9_chpe,mod10_chpe,mod11_chpe,mod12_chpe,mod13_chpe,mod14_chpe,mod15_chpe,mod16_chpe,mod17_chpe,mod18_chpe,mod19_chpe,mod20_chpe)
chpe_results<-createAicTable(chpe_models)
summary(chpe_results)
capture.output(chpe_results,file="mhi_chpe.txt")

write.table((chpe_results[["table"]]),file = "mhi_chpe_AICTable.csv",sep = ",")

chpe.psi.ma<-modAvg(aic.tab=chpe_results,param="psi",index = 1:nrow(chpe_results$table),conf = 0.95,predict = F,global_mhi)
chpe.p.ma<-modAvg(aic.tab=chpe_results,param="p",index = 1:nrow(chpe_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chpe.psi.ma,file="mhi_chpe_psi.csv",sep=",")
write.table(chpe.p.ma,file="mhi_chpe_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHQU")
getwd()

chqu_count<-read.csv("CHQU_count.csv")

chqu_count<-data.frame(chqu_count,row.names = 1)

chqu<-createPao(data=chqu_count,unitcov=hab,survcov=obs)

is.pao(chqu)

names(chqu)
class(chqu)

chqu$unitcov
chqu$survcov

mod1_chqu<-occMod(model=list(psi~1,p~1),data=chqu,type="so")
mod2_chqu<-occMod(model=list(psi~Lat,p~1),data=chqu,type="so")
mod3_chqu<-occMod(model=list(psi~Long,p~1),data=chqu,type="so")
mod4_chqu<-occMod(model=list(psi~Lat+Long,p~1),data=chqu,type="so")
mod5_chqu<-occMod(model=list(psi~Hab,p~1),data=chqu,type="so")
mod6_chqu<-occMod(model=list(psi~Hab+Depth,p~1),data=chqu,type="so")
mod7_chqu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chqu,type="so")
mod8_chqu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chqu,type="so")
mod9_chqu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chqu,type="so")
mod10_chqu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chqu,type="so")
mod11_chqu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chqu,type="so")
mod12_chqu<-occMod(model=list(psi~1,p~Effort),data=chqu,type="so")
mod13_chqu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chqu,type="so")
mod14_chqu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chqu,type="so")
mod15_chqu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chqu,type="so")
mod16_chqu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chqu,type="so")
mod17_chqu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chqu,type="so")
mod18_chqu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chqu,type="so")
mod19_chqu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chqu,type="so")
mod20_chqu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chqu,type="so")

chqu_models<-list(mod1_chqu,mod2_chqu,mod3_chqu,mod4_chqu,mod5_chqu,mod6_chqu,mod7_chqu,mod8_chqu,mod9_chqu,mod10_chqu,mod11_chqu,mod12_chqu,mod13_chqu,mod14_chqu,mod15_chqu,mod16_chqu,mod17_chqu,mod18_chqu,mod19_chqu,mod20_chqu)
chqu_results<-createAicTable(chqu_models)
summary(chqu_results)
capture.output(chqu_results,file="mhi_chqu.txt")

write.table((chqu_results[["table"]]),file = "mhi_chqu_AICTable.csv",sep = ",")

chqu.psi.ma<-modAvg(aic.tab=chqu_results,param="psi",index = 1:nrow(chqu_results$table),conf = 0.95,predict = F,global_mhi)
chqu.p.ma<-modAvg(aic.tab=chqu_results,param="p",index = 1:nrow(chqu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chqu.psi.ma,file="mhi_chqu_psi.csv",sep=",")
write.table(chqu.p.ma,file="mhi_chqu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHRE")
getwd()

chre_count<-read.csv("CHRE_count.csv")

chre_count<-data.frame(chre_count,row.names = 1)

chre<-createPao(data=chre_count,unitcov=hab,survcov=obs)

is.pao(chre)

names(chre)
class(chre)

chre$unitcov
chre$survcov

mod1_chre<-occMod(model=list(psi~1,p~1),data=chre,type="so")
mod2_chre<-occMod(model=list(psi~Lat,p~1),data=chre,type="so")
mod3_chre<-occMod(model=list(psi~Long,p~1),data=chre,type="so")
mod4_chre<-occMod(model=list(psi~Lat+Long,p~1),data=chre,type="so")
mod5_chre<-occMod(model=list(psi~Hab,p~1),data=chre,type="so")
mod6_chre<-occMod(model=list(psi~Hab+Depth,p~1),data=chre,type="so")
mod7_chre<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chre,type="so")
mod8_chre<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chre,type="so")
mod9_chre<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chre,type="so")
mod10_chre<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chre,type="so")
mod11_chre<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chre,type="so")
mod12_chre<-occMod(model=list(psi~1,p~Effort),data=chre,type="so")
mod13_chre<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chre,type="so")
mod14_chre<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chre,type="so")
mod15_chre<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chre,type="so")
mod16_chre<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chre,type="so")
mod17_chre<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chre,type="so")
mod18_chre<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chre,type="so")
mod19_chre<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chre,type="so")
mod20_chre<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chre,type="so")

chre_models<-list(mod1_chre,mod2_chre,mod3_chre,mod4_chre,mod5_chre,mod6_chre,mod7_chre,mod8_chre,mod9_chre,mod10_chre,mod11_chre,mod12_chre,mod13_chre,mod14_chre,mod15_chre,mod16_chre,mod17_chre,mod18_chre,mod19_chre,mod20_chre)
chre_results<-createAicTable(chre_models)
summary(chre_results)
capture.output(chre_results,file="mhi_chre.txt")

write.table((chre_results[["table"]]),file = "mhi_chre_AICTable.csv",sep = ",")

chre.psi.ma<-modAvg(aic.tab=chre_results,param="psi",index = 1:nrow(chre_results$table),conf = 0.95,predict = F,global_mhi)
chre.p.ma<-modAvg(aic.tab=chre_results,param="p",index = 1:nrow(chre_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chre.psi.ma,file="mhi_chre_psi.csv",sep=",")
write.table(chre.p.ma,file="mhi_chre_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHSO")
getwd()

chso_count<-read.csv("CHSO_count.csv")

chso_count<-data.frame(chso_count,row.names = 1)

chso<-createPao(data=chso_count,unitcov=hab,survcov=obs)

is.pao(chso)

names(chso)
class(chso)

chso$unitcov
chso$survcov

mod1_chso<-occMod(model=list(psi~1,p~1),data=chso,type="so")
mod2_chso<-occMod(model=list(psi~Lat,p~1),data=chso,type="so")
mod3_chso<-occMod(model=list(psi~Long,p~1),data=chso,type="so")
mod4_chso<-occMod(model=list(psi~Lat+Long,p~1),data=chso,type="so")
mod5_chso<-occMod(model=list(psi~Hab,p~1),data=chso,type="so")
mod6_chso<-occMod(model=list(psi~Hab+Depth,p~1),data=chso,type="so")
mod7_chso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chso,type="so")
mod8_chso<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chso,type="so")
mod9_chso<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chso,type="so")
mod10_chso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chso,type="so")
mod11_chso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chso,type="so")
mod12_chso<-occMod(model=list(psi~1,p~Effort),data=chso,type="so")
mod13_chso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chso,type="so")
mod14_chso<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chso,type="so")
mod15_chso<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chso,type="so")
mod16_chso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chso,type="so")
mod17_chso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chso,type="so")
mod18_chso<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chso,type="so")
mod19_chso<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chso,type="so")
mod20_chso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chso,type="so")

chso_models<-list(mod1_chso,mod2_chso,mod3_chso,mod4_chso,mod5_chso,mod6_chso,mod7_chso,mod8_chso,mod9_chso,mod10_chso,mod11_chso,mod12_chso,mod13_chso,mod14_chso,mod15_chso,mod16_chso,mod17_chso,mod18_chso,mod19_chso,mod20_chso)
chso_results<-createAicTable(chso_models)
summary(chso_results)
capture.output(chso_results,file="mhi_chso.txt")

write.table((chso_results[["table"]]),file = "mhi_chso_AICTable.csv",sep = ",")

chso.psi.ma<-modAvg(aic.tab=chso_results,param="psi",index = 1:nrow(chso_results$table),conf = 0.95,predict = F,global_mhi)
chso.p.ma<-modAvg(aic.tab=chso_results,param="p",index = 1:nrow(chso_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chso.psi.ma,file="mhi_chso_psi.csv",sep=",")
write.table(chso.p.ma,file="mhi_chso_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHTI")
getwd()

chti_count<-read.csv("CHTI_count.csv")

chti_count<-data.frame(chti_count,row.names = 1)

chti<-createPao(data=chti_count,unitcov=hab,survcov=obs)

is.pao(chti)

names(chti)
class(chti)

chti$unitcov
chti$survcov

mod1_chti<-occMod(model=list(psi~1,p~1),data=chti,type="so")
mod2_chti<-occMod(model=list(psi~Lat,p~1),data=chti,type="so")
mod3_chti<-occMod(model=list(psi~Long,p~1),data=chti,type="so")
mod4_chti<-occMod(model=list(psi~Lat+Long,p~1),data=chti,type="so")
mod5_chti<-occMod(model=list(psi~Hab,p~1),data=chti,type="so")
mod6_chti<-occMod(model=list(psi~Hab+Depth,p~1),data=chti,type="so")
mod7_chti<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chti,type="so")
mod8_chti<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chti,type="so")
mod9_chti<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chti,type="so")
mod10_chti<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chti,type="so")
mod11_chti<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chti,type="so")
mod12_chti<-occMod(model=list(psi~1,p~Effort),data=chti,type="so")
mod13_chti<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chti,type="so")
mod14_chti<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chti,type="so")
mod15_chti<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chti,type="so")
mod16_chti<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chti,type="so")
mod17_chti<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chti,type="so")
mod18_chti<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chti,type="so")
mod19_chti<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chti,type="so")
mod20_chti<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chti,type="so")

chti_models<-list(mod1_chti,mod2_chti,mod3_chti,mod4_chti,mod5_chti,mod6_chti,mod7_chti,mod8_chti,mod9_chti,mod10_chti,mod11_chti,mod12_chti,mod13_chti,mod14_chti,mod15_chti,mod16_chti,mod17_chti,mod18_chti,mod19_chti,mod20_chti)
chti_results<-createAicTable(chti_models)
summary(chti_results)
capture.output(chti_results,file="mhi_chti.txt")

write.table((chti_results[["table"]]),file = "mhi_chti_AICTable.csv",sep = ",")

chti.psi.ma<-modAvg(aic.tab=chti_results,param="psi",index = 1:nrow(chti_results$table),conf = 0.95,predict = F,global_mhi)
chti.p.ma<-modAvg(aic.tab=chti_results,param="p",index = 1:nrow(chti_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chti.psi.ma,file="mhi_chti_psi.csv",sep=",")
write.table(chti.p.ma,file="mhi_chti_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHUB")
getwd()

chub_count<-read.csv("CHUB_count.csv")

chub_count<-data.frame(chub_count,row.names = 1)

chub<-createPao(data=chub_count,unitcov=hab,survcov=obs)

is.pao(chub)

names(chub)
class(chub)

chub$unitcov
chub$survcov

mod1_chub<-occMod(model=list(psi~1,p~1),data=chub,type="so")
mod2_chub<-occMod(model=list(psi~Lat,p~1),data=chub,type="so")
mod3_chub<-occMod(model=list(psi~Long,p~1),data=chub,type="so")
mod4_chub<-occMod(model=list(psi~Lat+Long,p~1),data=chub,type="so")
mod5_chub<-occMod(model=list(psi~Hab,p~1),data=chub,type="so")
mod6_chub<-occMod(model=list(psi~Hab+Depth,p~1),data=chub,type="so")
mod7_chub<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chub,type="so")
mod8_chub<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chub,type="so")
mod9_chub<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chub,type="so")
mod10_chub<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chub,type="so")
mod11_chub<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chub,type="so")
mod12_chub<-occMod(model=list(psi~1,p~Effort),data=chub,type="so")
mod13_chub<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chub,type="so")
mod14_chub<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chub,type="so")
mod15_chub<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chub,type="so")
mod16_chub<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chub,type="so")
mod17_chub<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chub,type="so")
mod18_chub<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chub,type="so")
mod19_chub<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chub,type="so")
mod20_chub<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chub,type="so")

chub_models<-list(mod1_chub,mod2_chub,mod3_chub,mod4_chub,mod5_chub,mod6_chub,mod7_chub,mod8_chub,mod9_chub,mod10_chub,mod11_chub,mod12_chub,mod13_chub,mod14_chub,mod15_chub,mod16_chub,mod17_chub,mod18_chub,mod19_chub,mod20_chub)
chub_results<-createAicTable(chub_models)
summary(chub_results)
capture.output(chub_results,file="mhi_chub.txt")

write.table((chub_results[["table"]]),file = "mhi_chub_AICTable.csv",sep = ",")

chub.psi.ma<-modAvg(aic.tab=chub_results,param="psi",index = 1:nrow(chub_results$table),conf = 0.95,predict = F,global_mhi)
chub.p.ma<-modAvg(aic.tab=chub_results,param="p",index = 1:nrow(chub_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chub.psi.ma,file="mhi_chub_psi.csv",sep=",")
write.table(chub.p.ma,file="mhi_chub_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHUN")
getwd()

chun_count<-read.csv("CHUN_count.csv")

chun_count<-data.frame(chun_count,row.names = 1)

chun<-createPao(data=chun_count,unitcov=hab,survcov=obs)

is.pao(chun)

names(chun)
class(chun)

chun$unitcov
chun$survcov

mod1_chun<-occMod(model=list(psi~1,p~1),data=chun,type="so")
mod2_chun<-occMod(model=list(psi~Lat,p~1),data=chun,type="so")
mod3_chun<-occMod(model=list(psi~Long,p~1),data=chun,type="so")
mod4_chun<-occMod(model=list(psi~Lat+Long,p~1),data=chun,type="so")
mod5_chun<-occMod(model=list(psi~Hab,p~1),data=chun,type="so")
mod6_chun<-occMod(model=list(psi~Hab+Depth,p~1),data=chun,type="so")
mod7_chun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chun,type="so")
mod8_chun<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chun,type="so")
mod9_chun<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chun,type="so")
mod10_chun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chun,type="so")
mod11_chun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chun,type="so")
mod12_chun<-occMod(model=list(psi~1,p~Effort),data=chun,type="so")
mod13_chun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chun,type="so")
mod14_chun<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chun,type="so")
mod15_chun<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chun,type="so")
mod16_chun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chun,type="so")
mod17_chun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chun,type="so")
mod18_chun<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chun,type="so")
mod19_chun<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chun,type="so")
mod20_chun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chun,type="so")

chun_models<-list(mod1_chun,mod2_chun,mod3_chun,mod4_chun,mod5_chun,mod6_chun,mod7_chun,mod8_chun,mod9_chun,mod10_chun,mod11_chun,mod12_chun,mod13_chun,mod14_chun,mod15_chun,mod16_chun,mod17_chun,mod18_chun,mod19_chun,mod20_chun)
chun_results<-createAicTable(chun_models)
summary(chun_results)
capture.output(chun_results,file="mhi_chun.txt")

write.table((chun_results[["table"]]),file = "mhi_chun_AICTable.csv",sep = ",")

chun.psi.ma<-modAvg(aic.tab=chun_results,param="psi",index = 1:nrow(chun_results$table),conf = 0.95,predict = F,global_mhi)
chun.p.ma<-modAvg(aic.tab=chun_results,param="p",index = 1:nrow(chun_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chun.psi.ma,file="mhi_chun_psi.csv",sep=",")
write.table(chun.p.ma,file="mhi_chun_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHVA")
getwd()

chva_count<-read.csv("CHVA_count.csv")

chva_count<-data.frame(chva_count,row.names = 1)

chva<-createPao(data=chva_count,unitcov=hab,survcov=obs)

is.pao(chva)

names(chva)
class(chva)

chva$unitcov
chva$survcov

mod1_chva<-occMod(model=list(psi~1,p~1),data=chva,type="so")
mod2_chva<-occMod(model=list(psi~Lat,p~1),data=chva,type="so")
mod3_chva<-occMod(model=list(psi~Long,p~1),data=chva,type="so")
mod4_chva<-occMod(model=list(psi~Lat+Long,p~1),data=chva,type="so")
mod5_chva<-occMod(model=list(psi~Hab,p~1),data=chva,type="so")
mod6_chva<-occMod(model=list(psi~Hab+Depth,p~1),data=chva,type="so")
mod7_chva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chva,type="so")
mod8_chva<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chva,type="so")
mod9_chva<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chva,type="so")
mod10_chva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chva,type="so")
mod11_chva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chva,type="so")
mod12_chva<-occMod(model=list(psi~1,p~Effort),data=chva,type="so")
mod13_chva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chva,type="so")
mod14_chva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chva,type="so")
mod15_chva<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chva,type="so")
mod16_chva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chva,type="so")
mod17_chva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chva,type="so")
mod18_chva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chva,type="so")
mod19_chva<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chva,type="so")
mod20_chva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chva,type="so")

chva_models<-list(mod1_chva,mod2_chva,mod3_chva,mod4_chva,mod5_chva,mod6_chva,mod7_chva,mod8_chva,mod9_chva,mod10_chva,mod11_chva,mod12_chva,mod13_chva,mod14_chva,mod15_chva,mod16_chva,mod17_chva,mod18_chva,mod19_chva,mod20_chva)
chva_results<-createAicTable(chva_models)
summary(chva_results)
capture.output(chva_results,file="mhi_chva.txt")

write.table((chva_results[["table"]]),file = "mhi_chva_AICTable.csv",sep = ",")

chva.psi.ma<-modAvg(aic.tab=chva_results,param="psi",index = 1:nrow(chva_results$table),conf = 0.95,predict = F,global_mhi)
chva.p.ma<-modAvg(aic.tab=chva_results,param="p",index = 1:nrow(chva_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chva.psi.ma,file="mhi_chva_psi.csv",sep=",")
write.table(chva.p.ma,file="mhi_chva_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CHVE")
getwd()

chve_count<-read.csv("CHVE_count.csv")

chve_count<-data.frame(chve_count,row.names = 1)

chve<-createPao(data=chve_count,unitcov=hab,survcov=obs)

is.pao(chve)

names(chve)
class(chve)

chve$unitcov
chve$survcov

mod1_chve<-occMod(model=list(psi~1,p~1),data=chve,type="so")
mod2_chve<-occMod(model=list(psi~Lat,p~1),data=chve,type="so")
mod3_chve<-occMod(model=list(psi~Long,p~1),data=chve,type="so")
mod4_chve<-occMod(model=list(psi~Lat+Long,p~1),data=chve,type="so")
mod5_chve<-occMod(model=list(psi~Hab,p~1),data=chve,type="so")
mod6_chve<-occMod(model=list(psi~Hab+Depth,p~1),data=chve,type="so")
mod7_chve<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chve,type="so")
mod8_chve<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chve,type="so")
mod9_chve<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chve,type="so")
mod10_chve<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chve,type="so")
mod11_chve<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chve,type="so")
mod12_chve<-occMod(model=list(psi~1,p~Effort),data=chve,type="so")
mod13_chve<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chve,type="so")
mod14_chve<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chve,type="so")
mod15_chve<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chve,type="so")
mod16_chve<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chve,type="so")
mod17_chve<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chve,type="so")
mod18_chve<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chve,type="so")
mod19_chve<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chve,type="so")
mod20_chve<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chve,type="so")

chve_models<-list(mod1_chve,mod2_chve,mod3_chve,mod4_chve,mod5_chve,mod6_chve,mod7_chve,mod8_chve,mod9_chve,mod10_chve,mod11_chve,mod12_chve,mod13_chve,mod14_chve,mod15_chve,mod16_chve,mod17_chve,mod18_chve,mod19_chve,mod20_chve)
chve_results<-createAicTable(chve_models)
summary(chve_results)
capture.output(chve_results,file="mhi_chve.txt")

write.table((chve_results[["table"]]),file = "mhi_chve_AICTable.csv",sep = ",")

chve.psi.ma<-modAvg(aic.tab=chve_results,param="psi",index = 1:nrow(chve_results$table),conf = 0.95,predict = F,global_mhi)
chve.p.ma<-modAvg(aic.tab=chve_results,param="p",index = 1:nrow(chve_results$table),conf = 0.95,predict = F,global_mhi)

write.table(chve.psi.ma,file="mhi_chve_psi.csv",sep=",")
write.table(chve.p.ma,file="mhi_chve_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CIFA")
getwd()

cifa_count<-read.csv("CIFA_count.csv")

cifa_count<-data.frame(cifa_count,row.names = 1)

cifa<-createPao(data=cifa_count,unitcov=hab,survcov=obs)

is.pao(cifa)

names(cifa)
class(cifa)

cifa$unitcov
cifa$survcov

mod1_cifa<-occMod(model=list(psi~1,p~1),data=cifa,type="so")
mod2_cifa<-occMod(model=list(psi~Lat,p~1),data=cifa,type="so")
mod3_cifa<-occMod(model=list(psi~Long,p~1),data=cifa,type="so")
mod4_cifa<-occMod(model=list(psi~Lat+Long,p~1),data=cifa,type="so")
mod5_cifa<-occMod(model=list(psi~Hab,p~1),data=cifa,type="so")
mod6_cifa<-occMod(model=list(psi~Hab+Depth,p~1),data=cifa,type="so")
mod7_cifa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cifa,type="so")
mod8_cifa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cifa,type="so")
mod9_cifa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cifa,type="so")
mod10_cifa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cifa,type="so")
mod11_cifa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cifa,type="so")
mod12_cifa<-occMod(model=list(psi~1,p~Effort),data=cifa,type="so")
mod13_cifa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cifa,type="so")
mod14_cifa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cifa,type="so")
mod15_cifa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cifa,type="so")
mod16_cifa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cifa,type="so")
mod17_cifa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cifa,type="so")
mod18_cifa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cifa,type="so")
mod19_cifa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cifa,type="so")
mod20_cifa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cifa,type="so")

cifa_models<-list(mod1_cifa,mod2_cifa,mod3_cifa,mod4_cifa,mod5_cifa,mod6_cifa,mod7_cifa,mod8_cifa,mod9_cifa,mod10_cifa,mod11_cifa,mod12_cifa,mod13_cifa,mod14_cifa,mod15_cifa,mod16_cifa,mod17_cifa,mod18_cifa,mod19_cifa,mod20_cifa)
cifa_results<-createAicTable(cifa_models)
summary(cifa_results)
capture.output(cifa_results,file="mhi_cifa.txt")

write.table((cifa_results[["table"]]),file = "mhi_cifa_AICTable.csv",sep = ",")

cifa.psi.ma<-modAvg(aic.tab=cifa_results,param="psi",index = 1:nrow(cifa_results$table),conf = 0.95,predict = F,global_mhi)
cifa.p.ma<-modAvg(aic.tab=cifa_results,param="p",index = 1:nrow(cifa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cifa.psi.ma,file="mhi_cifa_psi.csv",sep=",")
write.table(cifa.p.ma,file="mhi_cifa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CIJO")
getwd()

cijo_count<-read.csv("CIJO_count.csv")

cijo_count<-data.frame(cijo_count,row.names = 1)

cijo<-createPao(data=cijo_count,unitcov=hab,survcov=obs)

is.pao(cijo)

names(cijo)
class(cijo)

cijo$unitcov
cijo$survcov

mod1_cijo<-occMod(model=list(psi~1,p~1),data=cijo,type="so")
mod2_cijo<-occMod(model=list(psi~Lat,p~1),data=cijo,type="so")
mod3_cijo<-occMod(model=list(psi~Long,p~1),data=cijo,type="so")
mod4_cijo<-occMod(model=list(psi~Lat+Long,p~1),data=cijo,type="so")
mod5_cijo<-occMod(model=list(psi~Hab,p~1),data=cijo,type="so")
mod6_cijo<-occMod(model=list(psi~Hab+Depth,p~1),data=cijo,type="so")
mod7_cijo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cijo,type="so")
mod8_cijo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cijo,type="so")
mod9_cijo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cijo,type="so")
mod10_cijo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cijo,type="so")
mod11_cijo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cijo,type="so")
mod12_cijo<-occMod(model=list(psi~1,p~Effort),data=cijo,type="so")
mod13_cijo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cijo,type="so")
mod14_cijo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cijo,type="so")
mod15_cijo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cijo,type="so")
mod16_cijo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cijo,type="so")
mod17_cijo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cijo,type="so")
mod18_cijo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cijo,type="so")
mod19_cijo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cijo,type="so")
mod20_cijo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cijo,type="so")

cijo_models<-list(mod1_cijo,mod2_cijo,mod3_cijo,mod4_cijo,mod5_cijo,mod6_cijo,mod7_cijo,mod8_cijo,mod9_cijo,mod10_cijo,mod11_cijo,mod12_cijo,mod13_cijo,mod14_cijo,mod15_cijo,mod16_cijo,mod17_cijo,mod18_cijo,mod19_cijo,mod20_cijo)
cijo_results<-createAicTable(cijo_models)
summary(cijo_results)
capture.output(cijo_results,file="mhi_cijo.txt")

write.table((cijo_results[["table"]]),file = "mhi_cijo_AICTable.csv",sep = ",")

cijo.psi.ma<-modAvg(aic.tab=cijo_results,param="psi",index = 1:nrow(cijo_results$table),conf = 0.95,predict = F,global_mhi)
cijo.p.ma<-modAvg(aic.tab=cijo_results,param="p",index = 1:nrow(cijo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cijo.psi.ma,file="mhi_cijo_psi.csv",sep=",")
write.table(cijo.p.ma,file="mhi_cijo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CIOB")
getwd()

ciob_count<-read.csv("CIOB_count.csv")

ciob_count<-data.frame(ciob_count,row.names = 1)

ciob<-createPao(data=ciob_count,unitcov=hab,survcov=obs)

is.pao(ciob)

names(ciob)
class(ciob)

ciob$unitcov
ciob$survcov

mod1_ciob<-occMod(model=list(psi~1,p~1),data=ciob,type="so")
mod2_ciob<-occMod(model=list(psi~Lat,p~1),data=ciob,type="so")
mod3_ciob<-occMod(model=list(psi~Long,p~1),data=ciob,type="so")
mod4_ciob<-occMod(model=list(psi~Lat+Long,p~1),data=ciob,type="so")
mod5_ciob<-occMod(model=list(psi~Hab,p~1),data=ciob,type="so")
mod6_ciob<-occMod(model=list(psi~Hab+Depth,p~1),data=ciob,type="so")
mod7_ciob<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ciob,type="so")
mod8_ciob<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ciob,type="so")
mod9_ciob<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ciob,type="so")
mod10_ciob<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ciob,type="so")
mod11_ciob<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ciob,type="so")
mod12_ciob<-occMod(model=list(psi~1,p~Effort),data=ciob,type="so")
mod13_ciob<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ciob,type="so")
mod14_ciob<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ciob,type="so")
mod15_ciob<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ciob,type="so")
mod16_ciob<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ciob,type="so")
mod17_ciob<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ciob,type="so")
mod18_ciob<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ciob,type="so")
mod19_ciob<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ciob,type="so")
mod20_ciob<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ciob,type="so")

ciob_models<-list(mod1_ciob,mod2_ciob,mod3_ciob,mod4_ciob,mod5_ciob,mod6_ciob,mod7_ciob,mod8_ciob,mod9_ciob,mod10_ciob,mod11_ciob,mod12_ciob,mod13_ciob,mod14_ciob,mod15_ciob,mod16_ciob,mod17_ciob,mod18_ciob,mod19_ciob,mod20_ciob)
ciob_results<-createAicTable(ciob_models)
summary(ciob_results)
capture.output(ciob_results,file="mhi_ciob.txt")

write.table((ciob_results[["table"]]),file = "mhi_ciob_AICTable.csv",sep = ",")

ciob.psi.ma<-modAvg(aic.tab=ciob_results,param="psi",index = 1:nrow(ciob_results$table),conf = 0.95,predict = F,global_mhi)
ciob.p.ma<-modAvg(aic.tab=ciob_results,param="p",index = 1:nrow(ciob_results$table),conf = 0.95,predict = F,global_mhi)

write.table(ciob.psi.ma,file="mhi_ciob_psi.csv",sep=",")
write.table(ciob.p.ma,file="mhi_ciob_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CIPI")
getwd()

cipi_count<-read.csv("CIPI_count.csv")

cipi_count<-data.frame(cipi_count,row.names = 1)

cipi<-createPao(data=cipi_count,unitcov=hab,survcov=obs)

is.pao(cipi)

names(cipi)
class(cipi)

cipi$unitcov
cipi$survcov

mod1_cipi<-occMod(model=list(psi~1,p~1),data=cipi,type="so")
mod2_cipi<-occMod(model=list(psi~Lat,p~1),data=cipi,type="so")
mod3_cipi<-occMod(model=list(psi~Long,p~1),data=cipi,type="so")
mod4_cipi<-occMod(model=list(psi~Lat+Long,p~1),data=cipi,type="so")
mod5_cipi<-occMod(model=list(psi~Hab,p~1),data=cipi,type="so")
mod6_cipi<-occMod(model=list(psi~Hab+Depth,p~1),data=cipi,type="so")
mod7_cipi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cipi,type="so")
mod8_cipi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cipi,type="so")
mod9_cipi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cipi,type="so")
mod10_cipi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cipi,type="so")
mod11_cipi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cipi,type="so")
mod12_cipi<-occMod(model=list(psi~1,p~Effort),data=cipi,type="so")
mod13_cipi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cipi,type="so")
mod14_cipi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cipi,type="so")
mod15_cipi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cipi,type="so")
mod16_cipi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cipi,type="so")
mod17_cipi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cipi,type="so")
mod18_cipi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cipi,type="so")
mod19_cipi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cipi,type="so")
mod20_cipi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cipi,type="so")

cipi_models<-list(mod1_cipi,mod2_cipi,mod3_cipi,mod4_cipi,mod5_cipi,mod6_cipi,mod7_cipi,mod8_cipi,mod9_cipi,mod10_cipi,mod11_cipi,mod12_cipi,mod13_cipi,mod14_cipi,mod15_cipi,mod16_cipi,mod17_cipi,mod18_cipi,mod19_cipi,mod20_cipi)
cipi_results<-createAicTable(cipi_models)
summary(cipi_results)
capture.output(cipi_results,file="mhi_cipi.txt")

write.table((cipi_results[["table"]]),file = "mhi_cipi_AICTable.csv",sep = ",")

cipi.psi.ma<-modAvg(aic.tab=cipi_results,param="psi",index = 1:nrow(cipi_results$table),conf = 0.95,predict = F,global_mhi)
cipi.p.ma<-modAvg(aic.tab=cipi_results,param="p",index = 1:nrow(cipi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cipi.psi.ma,file="mhi_cipi_psi.csv",sep=",")
write.table(cipi.p.ma,file="mhi_cipi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CIVA")
getwd()

civa_count<-read.csv("CIVA_count.csv")

civa_count<-data.frame(civa_count,row.names = 1)

civa<-createPao(data=civa_count,unitcov=hab,survcov=obs)

is.pao(civa)

names(civa)
class(civa)

civa$unitcov
civa$survcov

mod1_civa<-occMod(model=list(psi~1,p~1),data=civa,type="so")
mod2_civa<-occMod(model=list(psi~Lat,p~1),data=civa,type="so")
mod3_civa<-occMod(model=list(psi~Long,p~1),data=civa,type="so")
mod4_civa<-occMod(model=list(psi~Lat+Long,p~1),data=civa,type="so")
mod5_civa<-occMod(model=list(psi~Hab,p~1),data=civa,type="so")
mod6_civa<-occMod(model=list(psi~Hab+Depth,p~1),data=civa,type="so")
mod7_civa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=civa,type="so")
mod8_civa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=civa,type="so")
mod9_civa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=civa,type="so")
mod10_civa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=civa,type="so")
mod11_civa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=civa,type="so")
mod12_civa<-occMod(model=list(psi~1,p~Effort),data=civa,type="so")
mod13_civa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=civa,type="so")
mod14_civa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=civa,type="so")
mod15_civa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=civa,type="so")
mod16_civa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=civa,type="so")
mod17_civa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=civa,type="so")
mod18_civa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=civa,type="so")
mod19_civa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=civa,type="so")
mod20_civa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=civa,type="so")

civa_models<-list(mod1_civa,mod2_civa,mod3_civa,mod4_civa,mod5_civa,mod6_civa,mod7_civa,mod8_civa,mod9_civa,mod10_civa,mod11_civa,mod12_civa,mod13_civa,mod14_civa,mod15_civa,mod16_civa,mod17_civa,mod18_civa,mod19_civa,mod20_civa)
civa_results<-createAicTable(civa_models)
summary(civa_results)
capture.output(civa_results,file="mhi_civa.txt")

write.table((civa_results[["table"]]),file = "mhi_civa_AICTable.csv",sep = ",")

civa.psi.ma<-modAvg(aic.tab=civa_results,param="psi",index = 1:nrow(civa_results$table),conf = 0.95,predict = F,global_mhi)
civa.p.ma<-modAvg(aic.tab=civa_results,param="p",index = 1:nrow(civa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(civa.psi.ma,file="mhi_civa_psi.csv",sep=",")
write.table(civa.p.ma,file="mhi_civa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/COBA")
getwd()

coba_count<-read.csv("COBA_count.csv")

coba_count<-data.frame(coba_count,row.names = 1)

coba<-createPao(data=coba_count,unitcov=hab,survcov=obs)

is.pao(coba)

names(coba)
class(coba)

coba$unitcov
coba$survcov

mod1_coba<-occMod(model=list(psi~1,p~1),data=coba,type="so")
mod2_coba<-occMod(model=list(psi~Lat,p~1),data=coba,type="so")
mod3_coba<-occMod(model=list(psi~Long,p~1),data=coba,type="so")
mod4_coba<-occMod(model=list(psi~Lat+Long,p~1),data=coba,type="so")
mod5_coba<-occMod(model=list(psi~Hab,p~1),data=coba,type="so")
mod6_coba<-occMod(model=list(psi~Hab+Depth,p~1),data=coba,type="so")
mod7_coba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=coba,type="so")
mod8_coba<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=coba,type="so")
mod9_coba<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=coba,type="so")
mod10_coba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=coba,type="so")
mod11_coba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=coba,type="so")
mod12_coba<-occMod(model=list(psi~1,p~Effort),data=coba,type="so")
mod13_coba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=coba,type="so")
mod14_coba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=coba,type="so")
mod15_coba<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=coba,type="so")
mod16_coba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=coba,type="so")
mod17_coba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=coba,type="so")
mod18_coba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=coba,type="so")
mod19_coba<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=coba,type="so")
mod20_coba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=coba,type="so")

coba_models<-list(mod1_coba,mod2_coba,mod3_coba,mod4_coba,mod5_coba,mod6_coba,mod7_coba,mod8_coba,mod9_coba,mod10_coba,mod11_coba,mod12_coba,mod13_coba,mod14_coba,mod15_coba,mod16_coba,mod17_coba,mod18_coba,mod19_coba,mod20_coba)
coba_results<-createAicTable(coba_models)
summary(coba_results)
capture.output(coba_results,file="mhi_coba.txt")

write.table((coba_results[["table"]]),file = "mhi_coba_AICTable.csv",sep = ",")

coba.psi.ma<-modAvg(aic.tab=coba_results,param="psi",index = 1:nrow(coba_results$table),conf = 0.95,predict = F,global_mhi)
coba.p.ma<-modAvg(aic.tab=coba_results,param="p",index = 1:nrow(coba_results$table),conf = 0.95,predict = F,global_mhi)

write.table(coba.psi.ma,file="mhi_coba_psi.csv",sep=",")
write.table(coba.p.ma,file="mhi_coba_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/COFL")
getwd()

cofl_count<-read.csv("COFL_count.csv")

cofl_count<-data.frame(cofl_count,row.names = 1)

cofl<-createPao(data=cofl_count,unitcov=hab,survcov=obs)

is.pao(cofl)

names(cofl)
class(cofl)

cofl$unitcov
cofl$survcov

mod1_cofl<-occMod(model=list(psi~1,p~1),data=cofl,type="so")
mod2_cofl<-occMod(model=list(psi~Lat,p~1),data=cofl,type="so")
mod3_cofl<-occMod(model=list(psi~Long,p~1),data=cofl,type="so")
mod4_cofl<-occMod(model=list(psi~Lat+Long,p~1),data=cofl,type="so")
mod5_cofl<-occMod(model=list(psi~Hab,p~1),data=cofl,type="so")
mod6_cofl<-occMod(model=list(psi~Hab+Depth,p~1),data=cofl,type="so")
mod7_cofl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cofl,type="so")
mod8_cofl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cofl,type="so")
mod9_cofl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cofl,type="so")
mod10_cofl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cofl,type="so")
mod11_cofl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cofl,type="so")
mod12_cofl<-occMod(model=list(psi~1,p~Effort),data=cofl,type="so")
mod13_cofl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cofl,type="so")
mod14_cofl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cofl,type="so")
mod15_cofl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cofl,type="so")
mod16_cofl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cofl,type="so")
mod17_cofl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cofl,type="so")
mod18_cofl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cofl,type="so")
mod19_cofl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cofl,type="so")
mod20_cofl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cofl,type="so")

cofl_models<-list(mod1_cofl,mod2_cofl,mod3_cofl,mod4_cofl,mod5_cofl,mod6_cofl,mod7_cofl,mod8_cofl,mod9_cofl,mod10_cofl,mod11_cofl,mod12_cofl,mod13_cofl,mod14_cofl,mod15_cofl,mod16_cofl,mod17_cofl,mod18_cofl,mod19_cofl,mod20_cofl)
cofl_results<-createAicTable(cofl_models)
summary(cofl_results)
capture.output(cofl_results,file="mhi_cofl.txt")

write.table((cofl_results[["table"]]),file = "mhi_cofl_AICTable.csv",sep = ",")

cofl.psi.ma<-modAvg(aic.tab=cofl_results,param="psi",index = 1:nrow(cofl_results$table),conf = 0.95,predict = F,global_mhi)
cofl.p.ma<-modAvg(aic.tab=cofl_results,param="p",index = 1:nrow(cofl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cofl.psi.ma,file="mhi_cofl_psi.csv",sep=",")
write.table(cofl.p.ma,file="mhi_cofl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/COGA")
getwd()

coga_count<-read.csv("COGA_count.csv")

coga_count<-data.frame(coga_count,row.names = 1)

coga<-createPao(data=coga_count,unitcov=hab,survcov=obs)

is.pao(coga)

names(coga)
class(coga)

coga$unitcov
coga$survcov

mod1_coga<-occMod(model=list(psi~1,p~1),data=coga,type="so")
mod2_coga<-occMod(model=list(psi~Lat,p~1),data=coga,type="so")
mod3_coga<-occMod(model=list(psi~Long,p~1),data=coga,type="so")
mod4_coga<-occMod(model=list(psi~Lat+Long,p~1),data=coga,type="so")
mod5_coga<-occMod(model=list(psi~Hab,p~1),data=coga,type="so")
mod6_coga<-occMod(model=list(psi~Hab+Depth,p~1),data=coga,type="so")
mod7_coga<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=coga,type="so")
mod8_coga<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=coga,type="so")
mod9_coga<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=coga,type="so")
mod10_coga<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=coga,type="so")
mod11_coga<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=coga,type="so")
mod12_coga<-occMod(model=list(psi~1,p~Effort),data=coga,type="so")
mod13_coga<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=coga,type="so")
mod14_coga<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=coga,type="so")
mod15_coga<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=coga,type="so")
mod16_coga<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=coga,type="so")
mod17_coga<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=coga,type="so")
mod18_coga<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=coga,type="so")
mod19_coga<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=coga,type="so")
mod20_coga<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=coga,type="so")

coga_models<-list(mod1_coga,mod2_coga,mod3_coga,mod4_coga,mod5_coga,mod6_coga,mod7_coga,mod8_coga,mod9_coga,mod10_coga,mod11_coga,mod12_coga,mod13_coga,mod14_coga,mod15_coga,mod16_coga,mod17_coga,mod18_coga,mod19_coga,mod20_coga)
coga_results<-createAicTable(coga_models)
summary(coga_results)
capture.output(coga_results,file="mhi_coga.txt")

write.table((coga_results[["table"]]),file = "mhi_coga_AICTable.csv",sep = ",")

coga.psi.ma<-modAvg(aic.tab=coga_results,param="psi",index = 1:nrow(coga_results$table),conf = 0.95,predict = F,global_mhi)
coga.p.ma<-modAvg(aic.tab=coga_results,param="p",index = 1:nrow(coga_results$table),conf = 0.95,predict = F,global_mhi)

write.table(coga.psi.ma,file="mhi_coga_psi.csv",sep=",")
write.table(coga.p.ma,file="mhi_coga_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CONG")
getwd()

cong_count<-read.csv("CONG_count.csv")

cong_count<-data.frame(cong_count,row.names = 1)

cong<-createPao(data=cong_count,unitcov=hab,survcov=obs)

is.pao(cong)

names(cong)
class(cong)

cong$unitcov
cong$survcov

mod1_cong<-occMod(model=list(psi~1,p~1),data=cong,type="so")
mod2_cong<-occMod(model=list(psi~Lat,p~1),data=cong,type="so")
mod3_cong<-occMod(model=list(psi~Long,p~1),data=cong,type="so")
mod4_cong<-occMod(model=list(psi~Lat+Long,p~1),data=cong,type="so")
mod5_cong<-occMod(model=list(psi~Hab,p~1),data=cong,type="so")
mod6_cong<-occMod(model=list(psi~Hab+Depth,p~1),data=cong,type="so")
mod7_cong<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cong,type="so")
mod8_cong<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cong,type="so")
mod9_cong<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cong,type="so")
mod10_cong<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cong,type="so")
mod11_cong<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cong,type="so")
mod12_cong<-occMod(model=list(psi~1,p~Effort),data=cong,type="so")
mod13_cong<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cong,type="so")
mod14_cong<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cong,type="so")
mod15_cong<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cong,type="so")
mod16_cong<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cong,type="so")
mod17_cong<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cong,type="so")
mod18_cong<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cong,type="so")
mod19_cong<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cong,type="so")
mod20_cong<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cong,type="so")

cong_models<-list(mod1_cong,mod2_cong,mod3_cong,mod4_cong,mod5_cong,mod6_cong,mod7_cong,mod8_cong,mod9_cong,mod10_cong,mod11_cong,mod12_cong,mod13_cong,mod14_cong,mod15_cong,mod16_cong,mod17_cong,mod18_cong,mod19_cong,mod20_cong)
cong_results<-createAicTable(cong_models)
summary(cong_results)
capture.output(cong_results,file="mhi_cong.txt")

write.table((cong_results[["table"]]),file = "mhi_cong_AICTable.csv",sep = ",")

cong.psi.ma<-modAvg(aic.tab=cong_results,param="psi",index = 1:nrow(cong_results$table),conf = 0.95,predict = F,global_mhi)
cong.p.ma<-modAvg(aic.tab=cong_results,param="p",index = 1:nrow(cong_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cong.psi.ma,file="mhi_cong_psi.csv",sep=",")
write.table(cong.p.ma,file="mhi_cong_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/COVE")
getwd()

cove_count<-read.csv("COVE_count.csv")

cove_count<-data.frame(cove_count,row.names = 1)

cove<-createPao(data=cove_count,unitcov=hab,survcov=obs)

is.pao(cove)

names(cove)
class(cove)

cove$unitcov
cove$survcov

mod1_cove<-occMod(model=list(psi~1,p~1),data=cove,type="so")
mod2_cove<-occMod(model=list(psi~Lat,p~1),data=cove,type="so")
mod3_cove<-occMod(model=list(psi~Long,p~1),data=cove,type="so")
mod4_cove<-occMod(model=list(psi~Lat+Long,p~1),data=cove,type="so")
mod5_cove<-occMod(model=list(psi~Hab,p~1),data=cove,type="so")
mod6_cove<-occMod(model=list(psi~Hab+Depth,p~1),data=cove,type="so")
mod7_cove<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cove,type="so")
mod8_cove<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cove,type="so")
mod9_cove<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cove,type="so")
mod10_cove<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cove,type="so")
mod11_cove<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cove,type="so")
mod12_cove<-occMod(model=list(psi~1,p~Effort),data=cove,type="so")
mod13_cove<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cove,type="so")
mod14_cove<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cove,type="so")
mod15_cove<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cove,type="so")
mod16_cove<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cove,type="so")
mod17_cove<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cove,type="so")
mod18_cove<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cove,type="so")
mod19_cove<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cove,type="so")
mod20_cove<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cove,type="so")

cove_models<-list(mod1_cove,mod2_cove,mod3_cove,mod4_cove,mod5_cove,mod6_cove,mod7_cove,mod8_cove,mod9_cove,mod10_cove,mod11_cove,mod12_cove,mod13_cove,mod14_cove,mod15_cove,mod16_cove,mod17_cove,mod18_cove,mod19_cove,mod20_cove)
cove_results<-createAicTable(cove_models)
summary(cove_results)
capture.output(cove_results,file="mhi_cove.txt")

write.table((cove_results[["table"]]),file = "mhi_cove_AICTable.csv",sep = ",")

cove.psi.ma<-modAvg(aic.tab=cove_results,param="psi",index = 1:nrow(cove_results$table),conf = 0.95,predict = F,global_mhi)
cove.p.ma<-modAvg(aic.tab=cove_results,param="p",index = 1:nrow(cove_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cove.psi.ma,file="mhi_cove_psi.csv",sep=",")
write.table(cove.p.ma,file="mhi_cove_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CTHA")
getwd()

ctha_count<-read.csv("CTHA_count.csv")

ctha_count<-data.frame(ctha_count,row.names = 1)

ctha<-createPao(data=ctha_count,unitcov=hab,survcov=obs)

is.pao(ctha)

names(ctha)
class(ctha)

ctha$unitcov
ctha$survcov

mod1_ctha<-occMod(model=list(psi~1,p~1),data=ctha,type="so")
mod2_ctha<-occMod(model=list(psi~Lat,p~1),data=ctha,type="so")
mod3_ctha<-occMod(model=list(psi~Long,p~1),data=ctha,type="so")
mod4_ctha<-occMod(model=list(psi~Lat+Long,p~1),data=ctha,type="so")
mod5_ctha<-occMod(model=list(psi~Hab,p~1),data=ctha,type="so")
mod6_ctha<-occMod(model=list(psi~Hab+Depth,p~1),data=ctha,type="so")
mod7_ctha<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ctha,type="so")
mod8_ctha<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ctha,type="so")
mod9_ctha<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ctha,type="so")
mod10_ctha<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ctha,type="so")
mod11_ctha<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ctha,type="so")
mod12_ctha<-occMod(model=list(psi~1,p~Effort),data=ctha,type="so")
mod13_ctha<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ctha,type="so")
mod14_ctha<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ctha,type="so")
mod15_ctha<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ctha,type="so")
mod16_ctha<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ctha,type="so")
mod17_ctha<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ctha,type="so")
mod18_ctha<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ctha,type="so")
mod19_ctha<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ctha,type="so")
mod20_ctha<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ctha,type="so")

ctha_models<-list(mod1_ctha,mod2_ctha,mod3_ctha,mod4_ctha,mod5_ctha,mod6_ctha,mod7_ctha,mod8_ctha,mod9_ctha,mod10_ctha,mod11_ctha,mod12_ctha,mod13_ctha,mod14_ctha,mod15_ctha,mod16_ctha,mod17_ctha,mod18_ctha,mod19_ctha,mod20_ctha)
ctha_results<-createAicTable(ctha_models)
summary(ctha_results)
capture.output(ctha_results,file="mhi_ctha.txt")

write.table((ctha_results[["table"]]),file = "mhi_ctha_AICTable.csv",sep = ",")

ctha.psi.ma<-modAvg(aic.tab=ctha_results,param="psi",index = 1:nrow(ctha_results$table),conf = 0.95,predict = F,global_mhi)
ctha.p.ma<-modAvg(aic.tab=ctha_results,param="p",index = 1:nrow(ctha_results$table),conf = 0.95,predict = F,global_mhi)

write.table(ctha.psi.ma,file="mhi_ctha_psi.csv",sep=",")
write.table(ctha.p.ma,file="mhi_ctha_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CTST")
getwd()

ctst_count<-read.csv("CTST_count.csv")

ctst_count<-data.frame(ctst_count,row.names = 1)

ctst<-createPao(data=ctst_count,unitcov=hab,survcov=obs)

is.pao(ctst)

names(ctst)
class(ctst)

ctst$unitcov
ctst$survcov

mod1_ctst<-occMod(model=list(psi~1,p~1),data=ctst,type="so")
mod2_ctst<-occMod(model=list(psi~Lat,p~1),data=ctst,type="so")
mod3_ctst<-occMod(model=list(psi~Long,p~1),data=ctst,type="so")
mod4_ctst<-occMod(model=list(psi~Lat+Long,p~1),data=ctst,type="so")
mod5_ctst<-occMod(model=list(psi~Hab,p~1),data=ctst,type="so")
mod6_ctst<-occMod(model=list(psi~Hab+Depth,p~1),data=ctst,type="so")
mod7_ctst<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ctst,type="so")
mod8_ctst<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ctst,type="so")
mod9_ctst<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ctst,type="so")
mod10_ctst<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ctst,type="so")
mod11_ctst<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ctst,type="so")
mod12_ctst<-occMod(model=list(psi~1,p~Effort),data=ctst,type="so")
mod13_ctst<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ctst,type="so")
mod14_ctst<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ctst,type="so")
mod15_ctst<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ctst,type="so")
mod16_ctst<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ctst,type="so")
mod17_ctst<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ctst,type="so")
mod18_ctst<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ctst,type="so")
mod19_ctst<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ctst,type="so")
mod20_ctst<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ctst,type="so")

ctst_models<-list(mod1_ctst,mod2_ctst,mod3_ctst,mod4_ctst,mod5_ctst,mod6_ctst,mod7_ctst,mod8_ctst,mod9_ctst,mod10_ctst,mod11_ctst,mod12_ctst,mod13_ctst,mod14_ctst,mod15_ctst,mod16_ctst,mod17_ctst,mod18_ctst,mod19_ctst,mod20_ctst)
ctst_results<-createAicTable(ctst_models)
summary(ctst_results)
capture.output(ctst_results,file="mhi_ctst.txt")

write.table((ctst_results[["table"]]),file = "mhi_ctst_AICTable.csv",sep = ",")

ctst.psi.ma<-modAvg(aic.tab=ctst_results,param="psi",index = 1:nrow(ctst_results$table),conf = 0.95,predict = F,global_mhi)
ctst.p.ma<-modAvg(aic.tab=ctst_results,param="p",index = 1:nrow(ctst_results$table),conf = 0.95,predict = F,global_mhi)

write.table(ctst.psi.ma,file="mhi_ctst_psi.csv",sep=",")
write.table(ctst.p.ma,file="mhi_ctst_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/CYLE")
getwd()

cyle_count<-read.csv("CYLE_count.csv")

cyle_count<-data.frame(cyle_count,row.names = 1)

cyle<-createPao(data=cyle_count,unitcov=hab,survcov=obs)

is.pao(cyle)

names(cyle)
class(cyle)

cyle$unitcov
cyle$survcov

mod1_cyle<-occMod(model=list(psi~1,p~1),data=cyle,type="so")
mod2_cyle<-occMod(model=list(psi~Lat,p~1),data=cyle,type="so")
mod3_cyle<-occMod(model=list(psi~Long,p~1),data=cyle,type="so")
mod4_cyle<-occMod(model=list(psi~Lat+Long,p~1),data=cyle,type="so")
mod5_cyle<-occMod(model=list(psi~Hab,p~1),data=cyle,type="so")
mod6_cyle<-occMod(model=list(psi~Hab+Depth,p~1),data=cyle,type="so")
mod7_cyle<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cyle,type="so")
mod8_cyle<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cyle,type="so")
mod9_cyle<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cyle,type="so")
mod10_cyle<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cyle,type="so")
mod11_cyle<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cyle,type="so")
mod12_cyle<-occMod(model=list(psi~1,p~Effort),data=cyle,type="so")
mod13_cyle<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cyle,type="so")
mod14_cyle<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cyle,type="so")
mod15_cyle<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cyle,type="so")
mod16_cyle<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cyle,type="so")
mod17_cyle<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cyle,type="so")
mod18_cyle<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cyle,type="so")
mod19_cyle<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cyle,type="so")
mod20_cyle<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cyle,type="so")

cyle_models<-list(mod1_cyle,mod2_cyle,mod3_cyle,mod4_cyle,mod5_cyle,mod6_cyle,mod7_cyle,mod8_cyle,mod9_cyle,mod10_cyle,mod11_cyle,mod12_cyle,mod13_cyle,mod14_cyle,mod15_cyle,mod16_cyle,mod17_cyle,mod18_cyle,mod19_cyle,mod20_cyle)
cyle_results<-createAicTable(cyle_models)
summary(cyle_results)
capture.output(cyle_results,file="mhi_cyle.txt")

write.table((cyle_results[["table"]]),file = "mhi_cyle_AICTable.csv",sep = ",")

cyle.psi.ma<-modAvg(aic.tab=cyle_results,param="psi",index = 1:nrow(cyle_results$table),conf = 0.95,predict = F,global_mhi)
cyle.p.ma<-modAvg(aic.tab=cyle_results,param="p",index = 1:nrow(cyle_results$table),conf = 0.95,predict = F,global_mhi)

write.table(cyle.psi.ma,file="mhi_cyle_psi.csv",sep=",")
write.table(cyle.p.ma,file="mhi_cyle_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/DAAL")
getwd()

daal_count<-read.csv("DAAL_count.csv")

daal_count<-data.frame(daal_count,row.names = 1)

daal<-createPao(data=daal_count,unitcov=hab,survcov=obs)

is.pao(daal)

names(daal)
class(daal)

daal$unitcov
daal$survcov

mod1_daal<-occMod(model=list(psi~1,p~1),data=daal,type="so")
mod2_daal<-occMod(model=list(psi~Lat,p~1),data=daal,type="so")
mod3_daal<-occMod(model=list(psi~Long,p~1),data=daal,type="so")
mod4_daal<-occMod(model=list(psi~Lat+Long,p~1),data=daal,type="so")
mod5_daal<-occMod(model=list(psi~Hab,p~1),data=daal,type="so")
mod6_daal<-occMod(model=list(psi~Hab+Depth,p~1),data=daal,type="so")
mod7_daal<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=daal,type="so")
mod8_daal<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=daal,type="so")
mod9_daal<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=daal,type="so")
mod10_daal<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=daal,type="so")
mod11_daal<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=daal,type="so")
mod12_daal<-occMod(model=list(psi~1,p~Effort),data=daal,type="so")
mod13_daal<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=daal,type="so")
mod14_daal<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=daal,type="so")
mod15_daal<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=daal,type="so")
mod16_daal<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=daal,type="so")
mod17_daal<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=daal,type="so")
mod18_daal<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=daal,type="so")
mod19_daal<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=daal,type="so")
mod20_daal<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=daal,type="so")

daal_models<-list(mod1_daal,mod2_daal,mod3_daal,mod4_daal,mod5_daal,mod6_daal,mod7_daal,mod8_daal,mod9_daal,mod10_daal,mod11_daal,mod12_daal,mod13_daal,mod14_daal,mod15_daal,mod16_daal,mod17_daal,mod18_daal,mod19_daal,mod20_daal)
daal_results<-createAicTable(daal_models)
summary(daal_results)
capture.output(daal_results,file="mhi_daal.txt")

write.table((daal_results[["table"]]),file = "mhi_daal_AICTable.csv",sep = ",")

daal.psi.ma<-modAvg(aic.tab=daal_results,param="psi",index = 1:nrow(daal_results$table),conf = 0.95,predict = F,global_mhi)
daal.p.ma<-modAvg(aic.tab=daal_results,param="p",index = 1:nrow(daal_results$table),conf = 0.95,predict = F,global_mhi)

write.table(daal.psi.ma,file="mhi_daal_psi.csv",sep=",")
write.table(daal.p.ma,file="mhi_daal_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/DALA")
getwd()

dala_count<-read.csv("DALA_count.csv")

dala_count<-data.frame(dala_count,row.names = 1)

dala<-createPao(data=dala_count,unitcov=hab,survcov=obs)

is.pao(dala)

names(dala)
class(dala)

dala$unitcov
dala$survcov

mod1_dala<-occMod(model=list(psi~1,p~1),data=dala,type="so")
mod2_dala<-occMod(model=list(psi~Lat,p~1),data=dala,type="so")
mod3_dala<-occMod(model=list(psi~Long,p~1),data=dala,type="so")
mod4_dala<-occMod(model=list(psi~Lat+Long,p~1),data=dala,type="so")
mod5_dala<-occMod(model=list(psi~Hab,p~1),data=dala,type="so")
mod6_dala<-occMod(model=list(psi~Hab+Depth,p~1),data=dala,type="so")
mod7_dala<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=dala,type="so")
mod8_dala<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=dala,type="so")
mod9_dala<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=dala,type="so")
mod10_dala<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=dala,type="so")
mod11_dala<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=dala,type="so")
mod12_dala<-occMod(model=list(psi~1,p~Effort),data=dala,type="so")
mod13_dala<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=dala,type="so")
mod14_dala<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=dala,type="so")
mod15_dala<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=dala,type="so")
mod16_dala<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=dala,type="so")
mod17_dala<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=dala,type="so")
mod18_dala<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=dala,type="so")
mod19_dala<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=dala,type="so")
mod20_dala<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=dala,type="so")

dala_models<-list(mod1_dala,mod2_dala,mod3_dala,mod4_dala,mod5_dala,mod6_dala,mod7_dala,mod8_dala,mod9_dala,mod10_dala,mod11_dala,mod12_dala,mod13_dala,mod14_dala,mod15_dala,mod16_dala,mod17_dala,mod18_dala,mod19_dala,mod20_dala)
dala_results<-createAicTable(dala_models)
summary(dala_results)
capture.output(dala_results,file="mhi_dala.txt")

write.table((dala_results[["table"]]),file = "mhi_dala_AICTable.csv",sep = ",")

dala.psi.ma<-modAvg(aic.tab=dala_results,param="psi",index = 1:nrow(dala_results$table),conf = 0.95,predict = F,global_mhi)
dala.p.ma<-modAvg(aic.tab=dala_results,param="p",index = 1:nrow(dala_results$table),conf = 0.95,predict = F,global_mhi)

write.table(dala.psi.ma,file="mhi_dala_psi.csv",sep=",")
write.table(dala.p.ma,file="mhi_dala_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/DASY")
getwd()

dasy_count<-read.csv("DASY_count.csv")

dasy_count<-data.frame(dasy_count,row.names = 1)

dasy<-createPao(data=dasy_count,unitcov=hab,survcov=obs)

is.pao(dasy)

names(dasy)
class(dasy)

dasy$unitcov
dasy$survcov

mod1_dasy<-occMod(model=list(psi~1,p~1),data=dasy,type="so")
mod2_dasy<-occMod(model=list(psi~Lat,p~1),data=dasy,type="so")
mod3_dasy<-occMod(model=list(psi~Long,p~1),data=dasy,type="so")
mod4_dasy<-occMod(model=list(psi~Lat+Long,p~1),data=dasy,type="so")
mod5_dasy<-occMod(model=list(psi~Hab,p~1),data=dasy,type="so")
mod6_dasy<-occMod(model=list(psi~Hab+Depth,p~1),data=dasy,type="so")
mod7_dasy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=dasy,type="so")
mod8_dasy<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=dasy,type="so")
mod9_dasy<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=dasy,type="so")
mod10_dasy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=dasy,type="so")
mod11_dasy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=dasy,type="so")
mod12_dasy<-occMod(model=list(psi~1,p~Effort),data=dasy,type="so")
mod13_dasy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=dasy,type="so")
mod14_dasy<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=dasy,type="so")
mod15_dasy<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=dasy,type="so")
mod16_dasy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=dasy,type="so")
mod17_dasy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=dasy,type="so")
mod18_dasy<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=dasy,type="so")
mod19_dasy<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=dasy,type="so")
mod20_dasy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=dasy,type="so")

dasy_models<-list(mod1_dasy,mod2_dasy,mod3_dasy,mod4_dasy,mod5_dasy,mod6_dasy,mod7_dasy,mod8_dasy,mod9_dasy,mod10_dasy,mod11_dasy,mod12_dasy,mod13_dasy,mod14_dasy,mod15_dasy,mod16_dasy,mod17_dasy,mod18_dasy,mod19_dasy,mod20_dasy)
dasy_results<-createAicTable(dasy_models)
summary(dasy_results)
capture.output(dasy_results,file="mhi_dasy.txt")

write.table((dasy_results[["table"]]),file = "mhi_dasy_AICTable.csv",sep = ",")

dasy.psi.ma<-modAvg(aic.tab=dasy_results,param="psi",index = 1:nrow(dasy_results$table),conf = 0.95,predict = F,global_mhi)
dasy.p.ma<-modAvg(aic.tab=dasy_results,param="p",index = 1:nrow(dasy_results$table),conf = 0.95,predict = F,global_mhi)

write.table(dasy.psi.ma,file="mhi_dasy_psi.csv",sep=",")
write.table(dasy.p.ma,file="mhi_dasy_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/DEBA")
getwd()

deba_count<-read.csv("DEBA_count.csv")

deba_count<-data.frame(deba_count,row.names = 1)

deba<-createPao(data=deba_count,unitcov=hab,survcov=obs)

is.pao(deba)

names(deba)
class(deba)

deba$unitcov
deba$survcov

mod1_deba<-occMod(model=list(psi~1,p~1),data=deba,type="so")
mod2_deba<-occMod(model=list(psi~Lat,p~1),data=deba,type="so")
mod3_deba<-occMod(model=list(psi~Long,p~1),data=deba,type="so")
mod4_deba<-occMod(model=list(psi~Lat+Long,p~1),data=deba,type="so")
mod5_deba<-occMod(model=list(psi~Hab,p~1),data=deba,type="so")
mod6_deba<-occMod(model=list(psi~Hab+Depth,p~1),data=deba,type="so")
mod7_deba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=deba,type="so")
mod8_deba<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=deba,type="so")
mod9_deba<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=deba,type="so")
mod10_deba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=deba,type="so")
mod11_deba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=deba,type="so")
mod12_deba<-occMod(model=list(psi~1,p~Effort),data=deba,type="so")
mod13_deba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=deba,type="so")
mod14_deba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=deba,type="so")
mod15_deba<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=deba,type="so")
mod16_deba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=deba,type="so")
mod17_deba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=deba,type="so")
mod18_deba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=deba,type="so")
mod19_deba<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=deba,type="so")
mod20_deba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=deba,type="so")

deba_models<-list(mod1_deba,mod2_deba,mod3_deba,mod4_deba,mod5_deba,mod6_deba,mod7_deba,mod8_deba,mod9_deba,mod10_deba,mod11_deba,mod12_deba,mod13_deba,mod14_deba,mod15_deba,mod16_deba,mod17_deba,mod18_deba,mod19_deba,mod20_deba)
deba_results<-createAicTable(deba_models)
summary(deba_results)
capture.output(deba_results,file="mhi_deba.txt")

write.table((deba_results[["table"]]),file = "mhi_deba_AICTable.csv",sep = ",")

deba.psi.ma<-modAvg(aic.tab=deba_results,param="psi",index = 1:nrow(deba_results$table),conf = 0.95,predict = F,global_mhi)
deba.p.ma<-modAvg(aic.tab=deba_results,param="p",index = 1:nrow(deba_results$table),conf = 0.95,predict = F,global_mhi)

write.table(deba.psi.ma,file="mhi_deba_psi.csv",sep=",")
write.table(deba.p.ma,file="mhi_deba_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/DEMA")
getwd()

dema_count<-read.csv("DEMA_count.csv")

dema_count<-data.frame(dema_count,row.names = 1)

dema<-createPao(data=dema_count,unitcov=hab,survcov=obs)

is.pao(dema)

names(dema)
class(dema)

dema$unitcov
dema$survcov

mod1_dema<-occMod(model=list(psi~1,p~1),data=dema,type="so")
mod2_dema<-occMod(model=list(psi~Lat,p~1),data=dema,type="so")
mod3_dema<-occMod(model=list(psi~Long,p~1),data=dema,type="so")
mod4_dema<-occMod(model=list(psi~Lat+Long,p~1),data=dema,type="so")
mod5_dema<-occMod(model=list(psi~Hab,p~1),data=dema,type="so")
mod6_dema<-occMod(model=list(psi~Hab+Depth,p~1),data=dema,type="so")
mod7_dema<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=dema,type="so")
mod8_dema<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=dema,type="so")
mod9_dema<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=dema,type="so")
mod10_dema<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=dema,type="so")
mod11_dema<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=dema,type="so")
mod12_dema<-occMod(model=list(psi~1,p~Effort),data=dema,type="so")
mod13_dema<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=dema,type="so")
mod14_dema<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=dema,type="so")
mod15_dema<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=dema,type="so")
mod16_dema<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=dema,type="so")
mod17_dema<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=dema,type="so")
mod18_dema<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=dema,type="so")
mod19_dema<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=dema,type="so")
mod20_dema<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=dema,type="so")

dema_models<-list(mod1_dema,mod2_dema,mod3_dema,mod4_dema,mod5_dema,mod6_dema,mod7_dema,mod8_dema,mod9_dema,mod10_dema,mod11_dema,mod12_dema,mod13_dema,mod14_dema,mod15_dema,mod16_dema,mod17_dema,mod18_dema,mod19_dema,mod20_dema)
dema_results<-createAicTable(dema_models)
summary(dema_results)
capture.output(dema_results,file="mhi_dema.txt")

write.table((dema_results[["table"]]),file = "mhi_dema_AICTable.csv",sep = ",")

dema.psi.ma<-modAvg(aic.tab=dema_results,param="psi",index = 1:nrow(dema_results$table),conf = 0.95,predict = F,global_mhi)
dema.p.ma<-modAvg(aic.tab=dema_results,param="p",index = 1:nrow(dema_results$table),conf = 0.95,predict = F,global_mhi)

write.table(dema.psi.ma,file="mhi_dema_psi.csv",sep=",")
write.table(dema.p.ma,file="mhi_dema_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/DIHO")
getwd()

diho_count<-read.csv("DIHO_count.csv")

diho_count<-data.frame(diho_count,row.names = 1)

diho<-createPao(data=diho_count,unitcov=hab,survcov=obs)

is.pao(diho)

names(diho)
class(diho)

diho$unitcov
diho$survcov

mod1_diho<-occMod(model=list(psi~1,p~1),data=diho,type="so")
mod2_diho<-occMod(model=list(psi~Lat,p~1),data=diho,type="so")
mod3_diho<-occMod(model=list(psi~Long,p~1),data=diho,type="so")
mod4_diho<-occMod(model=list(psi~Lat+Long,p~1),data=diho,type="so")
mod5_diho<-occMod(model=list(psi~Hab,p~1),data=diho,type="so")
mod6_diho<-occMod(model=list(psi~Hab+Depth,p~1),data=diho,type="so")
mod7_diho<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=diho,type="so")
mod8_diho<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=diho,type="so")
mod9_diho<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=diho,type="so")
mod10_diho<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=diho,type="so")
mod11_diho<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=diho,type="so")
mod12_diho<-occMod(model=list(psi~1,p~Effort),data=diho,type="so")
mod13_diho<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=diho,type="so")
mod14_diho<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=diho,type="so")
mod15_diho<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=diho,type="so")
mod16_diho<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=diho,type="so")
mod17_diho<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=diho,type="so")
mod18_diho<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=diho,type="so")
mod19_diho<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=diho,type="so")
mod20_diho<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=diho,type="so")

diho_models<-list(mod1_diho,mod2_diho,mod3_diho,mod4_diho,mod5_diho,mod6_diho,mod7_diho,mod8_diho,mod9_diho,mod10_diho,mod11_diho,mod12_diho,mod13_diho,mod14_diho,mod15_diho,mod16_diho,mod17_diho,mod18_diho,mod19_diho,mod20_diho)
diho_results<-createAicTable(diho_models)
summary(diho_results)
capture.output(diho_results,file="mhi_diho.txt")

write.table((diho_results[["table"]]),file = "mhi_diho_AICTable.csv",sep = ",")

diho.psi.ma<-modAvg(aic.tab=diho_results,param="psi",index = 1:nrow(diho_results$table),conf = 0.95,predict = F,global_mhi)
diho.p.ma<-modAvg(aic.tab=diho_results,param="p",index = 1:nrow(diho_results$table),conf = 0.95,predict = F,global_mhi)

write.table(diho.psi.ma,file="mhi_diho_psi.csv",sep=",")
write.table(diho.p.ma,file="mhi_diho_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/DIHY")
getwd()

dihy_count<-read.csv("DIHY_count.csv")

dihy_count<-data.frame(dihy_count,row.names = 1)

dihy<-createPao(data=dihy_count,unitcov=hab,survcov=obs)

is.pao(dihy)

names(dihy)
class(dihy)

dihy$unitcov
dihy$survcov

mod1_dihy<-occMod(model=list(psi~1,p~1),data=dihy,type="so")
mod2_dihy<-occMod(model=list(psi~Lat,p~1),data=dihy,type="so")
mod3_dihy<-occMod(model=list(psi~Long,p~1),data=dihy,type="so")
mod4_dihy<-occMod(model=list(psi~Lat+Long,p~1),data=dihy,type="so")
mod5_dihy<-occMod(model=list(psi~Hab,p~1),data=dihy,type="so")
mod6_dihy<-occMod(model=list(psi~Hab+Depth,p~1),data=dihy,type="so")
mod7_dihy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=dihy,type="so")
mod8_dihy<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=dihy,type="so")
mod9_dihy<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=dihy,type="so")
mod10_dihy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=dihy,type="so")
mod11_dihy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=dihy,type="so")
mod12_dihy<-occMod(model=list(psi~1,p~Effort),data=dihy,type="so")
mod13_dihy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=dihy,type="so")
mod14_dihy<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=dihy,type="so")
mod15_dihy<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=dihy,type="so")
mod16_dihy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=dihy,type="so")
mod17_dihy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=dihy,type="so")
mod18_dihy<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=dihy,type="so")
mod19_dihy<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=dihy,type="so")
mod20_dihy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=dihy,type="so")

dihy_models<-list(mod1_dihy,mod2_dihy,mod3_dihy,mod4_dihy,mod5_dihy,mod6_dihy,mod7_dihy,mod8_dihy,mod9_dihy,mod10_dihy,mod11_dihy,mod12_dihy,mod13_dihy,mod14_dihy,mod15_dihy,mod16_dihy,mod17_dihy,mod18_dihy,mod19_dihy,mod20_dihy)
dihy_results<-createAicTable(dihy_models)
summary(dihy_results)
capture.output(dihy_results,file="mhi_dihy.txt")

write.table((dihy_results[["table"]]),file = "mhi_dihy_AICTable.csv",sep = ",")

dihy.psi.ma<-modAvg(aic.tab=dihy_results,param="psi",index = 1:nrow(dihy_results$table),conf = 0.95,predict = F,global_mhi)
dihy.p.ma<-modAvg(aic.tab=dihy_results,param="p",index = 1:nrow(dihy_results$table),conf = 0.95,predict = F,global_mhi)

write.table(dihy.psi.ma,file="mhi_dihy_psi.csv",sep=",")
write.table(dihy.p.ma,file="mhi_dihy_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ECNE")
getwd()

ecne_count<-read.csv("ECNE_count.csv")

ecne_count<-data.frame(ecne_count,row.names = 1)

ecne<-createPao(data=ecne_count,unitcov=hab,survcov=obs)

is.pao(ecne)

names(ecne)
class(ecne)

ecne$unitcov
ecne$survcov

mod1_ecne<-occMod(model=list(psi~1,p~1),data=ecne,type="so")
mod2_ecne<-occMod(model=list(psi~Lat,p~1),data=ecne,type="so")
mod3_ecne<-occMod(model=list(psi~Long,p~1),data=ecne,type="so")
mod4_ecne<-occMod(model=list(psi~Lat+Long,p~1),data=ecne,type="so")
mod5_ecne<-occMod(model=list(psi~Hab,p~1),data=ecne,type="so")
mod6_ecne<-occMod(model=list(psi~Hab+Depth,p~1),data=ecne,type="so")
mod7_ecne<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ecne,type="so")
mod8_ecne<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ecne,type="so")
mod9_ecne<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ecne,type="so")
mod10_ecne<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ecne,type="so")
mod11_ecne<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ecne,type="so")
mod12_ecne<-occMod(model=list(psi~1,p~Effort),data=ecne,type="so")
mod13_ecne<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ecne,type="so")
mod14_ecne<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ecne,type="so")
mod15_ecne<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ecne,type="so")
mod16_ecne<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ecne,type="so")
mod17_ecne<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ecne,type="so")
mod18_ecne<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ecne,type="so")
mod19_ecne<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ecne,type="so")
mod20_ecne<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ecne,type="so")

ecne_models<-list(mod1_ecne,mod2_ecne,mod3_ecne,mod4_ecne,mod5_ecne,mod6_ecne,mod7_ecne,mod8_ecne,mod9_ecne,mod10_ecne,mod11_ecne,mod12_ecne,mod13_ecne,mod14_ecne,mod15_ecne,mod16_ecne,mod17_ecne,mod18_ecne,mod19_ecne,mod20_ecne)
ecne_results<-createAicTable(ecne_models)
summary(ecne_results)
capture.output(ecne_results,file="mhi_ecne.txt")

write.table((ecne_results[["table"]]),file = "mhi_ecne_AICTable.csv",sep = ",")

ecne.psi.ma<-modAvg(aic.tab=ecne_results,param="psi",index = 1:nrow(ecne_results$table),conf = 0.95,predict = F,global_mhi)
ecne.p.ma<-modAvg(aic.tab=ecne_results,param="p",index = 1:nrow(ecne_results$table),conf = 0.95,predict = F,global_mhi)

write.table(ecne.psi.ma,file="mhi_ecne_psi.csv",sep=",")
write.table(ecne.p.ma,file="mhi_ecne_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ELBI")
getwd()

elbi_count<-read.csv("ELBI_count.csv")

elbi_count<-data.frame(elbi_count,row.names = 1)

elbi<-createPao(data=elbi_count,unitcov=hab,survcov=obs)

is.pao(elbi)

names(elbi)
class(elbi)

elbi$unitcov
elbi$survcov

mod1_elbi<-occMod(model=list(psi~1,p~1),data=elbi,type="so")
mod2_elbi<-occMod(model=list(psi~Lat,p~1),data=elbi,type="so")
mod3_elbi<-occMod(model=list(psi~Long,p~1),data=elbi,type="so")
mod4_elbi<-occMod(model=list(psi~Lat+Long,p~1),data=elbi,type="so")
mod5_elbi<-occMod(model=list(psi~Hab,p~1),data=elbi,type="so")
mod6_elbi<-occMod(model=list(psi~Hab+Depth,p~1),data=elbi,type="so")
mod7_elbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=elbi,type="so")
mod8_elbi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=elbi,type="so")
mod9_elbi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=elbi,type="so")
mod10_elbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=elbi,type="so")
mod11_elbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=elbi,type="so")
mod12_elbi<-occMod(model=list(psi~1,p~Effort),data=elbi,type="so")
mod13_elbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=elbi,type="so")
mod14_elbi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=elbi,type="so")
mod15_elbi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=elbi,type="so")
mod16_elbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=elbi,type="so")
mod17_elbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=elbi,type="so")
mod18_elbi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=elbi,type="so")
mod19_elbi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=elbi,type="so")
mod20_elbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=elbi,type="so")

elbi_models<-list(mod1_elbi,mod2_elbi,mod3_elbi,mod4_elbi,mod5_elbi,mod6_elbi,mod7_elbi,mod8_elbi,mod9_elbi,mod10_elbi,mod11_elbi,mod12_elbi,mod13_elbi,mod14_elbi,mod15_elbi,mod16_elbi,mod17_elbi,mod18_elbi,mod19_elbi,mod20_elbi)
elbi_results<-createAicTable(elbi_models)
summary(elbi_results)
capture.output(elbi_results,file="mhi_elbi.txt")

write.table((elbi_results[["table"]]),file = "mhi_elbi_AICTable.csv",sep = ",")

elbi.psi.ma<-modAvg(aic.tab=elbi_results,param="psi",index = 1:nrow(elbi_results$table),conf = 0.95,predict = F,global_mhi)
elbi.p.ma<-modAvg(aic.tab=elbi_results,param="p",index = 1:nrow(elbi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(elbi.psi.ma,file="mhi_elbi_psi.csv",sep=",")
write.table(elbi.p.ma,file="mhi_elbi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ENCA")
getwd()

enca_count<-read.csv("ENCA_count.csv")

enca_count<-data.frame(enca_count,row.names = 1)

enca<-createPao(data=enca_count,unitcov=hab,survcov=obs)

is.pao(enca)

names(enca)
class(enca)

enca$unitcov
enca$survcov

mod1_enca<-occMod(model=list(psi~1,p~1),data=enca,type="so")
mod2_enca<-occMod(model=list(psi~Lat,p~1),data=enca,type="so")
mod3_enca<-occMod(model=list(psi~Long,p~1),data=enca,type="so")
mod4_enca<-occMod(model=list(psi~Lat+Long,p~1),data=enca,type="so")
mod5_enca<-occMod(model=list(psi~Hab,p~1),data=enca,type="so")
mod6_enca<-occMod(model=list(psi~Hab+Depth,p~1),data=enca,type="so")
mod7_enca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=enca,type="so")
mod8_enca<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=enca,type="so")
mod9_enca<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=enca,type="so")
mod10_enca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=enca,type="so")
mod11_enca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=enca,type="so")
mod12_enca<-occMod(model=list(psi~1,p~Effort),data=enca,type="so")
mod13_enca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=enca,type="so")
mod14_enca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=enca,type="so")
mod15_enca<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=enca,type="so")
mod16_enca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=enca,type="so")
mod17_enca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=enca,type="so")
mod18_enca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=enca,type="so")
mod19_enca<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=enca,type="so")
mod20_enca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=enca,type="so")

enca_models<-list(mod1_enca,mod2_enca,mod3_enca,mod4_enca,mod5_enca,mod6_enca,mod7_enca,mod8_enca,mod9_enca,mod10_enca,mod11_enca,mod12_enca,mod13_enca,mod14_enca,mod15_enca,mod16_enca,mod17_enca,mod18_enca,mod19_enca,mod20_enca)
enca_results<-createAicTable(enca_models)
summary(enca_results)
capture.output(enca_results,file="mhi_enca.txt")

write.table((enca_results[["table"]]),file = "mhi_enca_AICTable.csv",sep = ",")

enca.psi.ma<-modAvg(aic.tab=enca_results,param="psi",index = 1:nrow(enca_results$table),conf = 0.95,predict = F,global_mhi)
enca.p.ma<-modAvg(aic.tab=enca_results,param="p",index = 1:nrow(enca_results$table),conf = 0.95,predict = F,global_mhi)

write.table(enca.psi.ma,file="mhi_enca_psi.csv",sep=",")
write.table(enca.p.ma,file="mhi_enca_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/EUAF")
getwd()

euaf_count<-read.csv("EUAF_count.csv")

euaf_count<-data.frame(euaf_count,row.names = 1)

euaf<-createPao(data=euaf_count,unitcov=hab,survcov=obs)

is.pao(euaf)

names(euaf)
class(euaf)

euaf$unitcov
euaf$survcov

mod1_euaf<-occMod(model=list(psi~1,p~1),data=euaf,type="so")
mod2_euaf<-occMod(model=list(psi~Lat,p~1),data=euaf,type="so")
mod3_euaf<-occMod(model=list(psi~Long,p~1),data=euaf,type="so")
mod4_euaf<-occMod(model=list(psi~Lat+Long,p~1),data=euaf,type="so")
mod5_euaf<-occMod(model=list(psi~Hab,p~1),data=euaf,type="so")
mod6_euaf<-occMod(model=list(psi~Hab+Depth,p~1),data=euaf,type="so")
mod7_euaf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=euaf,type="so")
mod8_euaf<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=euaf,type="so")
mod9_euaf<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=euaf,type="so")
mod10_euaf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=euaf,type="so")
mod11_euaf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=euaf,type="so")
mod12_euaf<-occMod(model=list(psi~1,p~Effort),data=euaf,type="so")
mod13_euaf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=euaf,type="so")
mod14_euaf<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=euaf,type="so")
mod15_euaf<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=euaf,type="so")
mod16_euaf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=euaf,type="so")
mod17_euaf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=euaf,type="so")
mod18_euaf<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=euaf,type="so")
mod19_euaf<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=euaf,type="so")
mod20_euaf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=euaf,type="so")

euaf_models<-list(mod1_euaf,mod2_euaf,mod3_euaf,mod4_euaf,mod5_euaf,mod6_euaf,mod7_euaf,mod8_euaf,mod9_euaf,mod10_euaf,mod11_euaf,mod12_euaf,mod13_euaf,mod14_euaf,mod15_euaf,mod16_euaf,mod17_euaf,mod18_euaf,mod19_euaf,mod20_euaf)
euaf_results<-createAicTable(euaf_models)
summary(euaf_results)
capture.output(euaf_results,file="mhi_euaf.txt")

write.table((euaf_results[["table"]]),file = "mhi_euaf_AICTable.csv",sep = ",")

euaf.psi.ma<-modAvg(aic.tab=euaf_results,param="psi",index = 1:nrow(euaf_results$table),conf = 0.95,predict = F,global_mhi)
euaf.p.ma<-modAvg(aic.tab=euaf_results,param="p",index = 1:nrow(euaf_results$table),conf = 0.95,predict = F,global_mhi)

write.table(euaf.psi.ma,file="mhi_euaf_psi.csv",sep=",")
write.table(euaf.p.ma,file="mhi_euaf_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/EXBR")
getwd()

exbr_count<-read.csv("EXBR_count.csv")

exbr_count<-data.frame(exbr_count,row.names = 1)

exbr<-createPao(data=exbr_count,unitcov=hab,survcov=obs)

is.pao(exbr)

names(exbr)
class(exbr)

exbr$unitcov
exbr$survcov

mod1_exbr<-occMod(model=list(psi~1,p~1),data=exbr,type="so")
mod2_exbr<-occMod(model=list(psi~Lat,p~1),data=exbr,type="so")
mod3_exbr<-occMod(model=list(psi~Long,p~1),data=exbr,type="so")
mod4_exbr<-occMod(model=list(psi~Lat+Long,p~1),data=exbr,type="so")
mod5_exbr<-occMod(model=list(psi~Hab,p~1),data=exbr,type="so")
mod6_exbr<-occMod(model=list(psi~Hab+Depth,p~1),data=exbr,type="so")
mod7_exbr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=exbr,type="so")
mod8_exbr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=exbr,type="so")
mod9_exbr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=exbr,type="so")
mod10_exbr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=exbr,type="so")
mod11_exbr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=exbr,type="so")
mod12_exbr<-occMod(model=list(psi~1,p~Effort),data=exbr,type="so")
mod13_exbr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=exbr,type="so")
mod14_exbr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=exbr,type="so")
mod15_exbr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=exbr,type="so")
mod16_exbr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=exbr,type="so")
mod17_exbr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=exbr,type="so")
mod18_exbr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=exbr,type="so")
mod19_exbr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=exbr,type="so")
mod20_exbr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=exbr,type="so")

exbr_models<-list(mod1_exbr,mod2_exbr,mod3_exbr,mod4_exbr,mod5_exbr,mod6_exbr,mod7_exbr,mod8_exbr,mod9_exbr,mod10_exbr,mod11_exbr,mod12_exbr,mod13_exbr,mod14_exbr,mod15_exbr,mod16_exbr,mod17_exbr,mod18_exbr,mod19_exbr,mod20_exbr)
exbr_results<-createAicTable(exbr_models)
summary(exbr_results)
capture.output(exbr_results,file="mhi_exbr.txt")

write.table((exbr_results[["table"]]),file = "mhi_exbr_AICTable.csv",sep = ",")

exbr.psi.ma<-modAvg(aic.tab=exbr_results,param="psi",index = 1:nrow(exbr_results$table),conf = 0.95,predict = F,global_mhi)
exbr.p.ma<-modAvg(aic.tab=exbr_results,param="p",index = 1:nrow(exbr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(exbr.psi.ma,file="mhi_exbr_psi.csv",sep=",")
write.table(exbr.p.ma,file="mhi_exbr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/FICO")
getwd()

fico_count<-read.csv("FICO_count.csv")

fico_count<-data.frame(fico_count,row.names = 1)

fico<-createPao(data=fico_count,unitcov=hab,survcov=obs)

is.pao(fico)

names(fico)
class(fico)

fico$unitcov
fico$survcov

mod1_fico<-occMod(model=list(psi~1,p~1),data=fico,type="so")
mod2_fico<-occMod(model=list(psi~Lat,p~1),data=fico,type="so")
mod3_fico<-occMod(model=list(psi~Long,p~1),data=fico,type="so")
mod4_fico<-occMod(model=list(psi~Lat+Long,p~1),data=fico,type="so")
mod5_fico<-occMod(model=list(psi~Hab,p~1),data=fico,type="so")
mod6_fico<-occMod(model=list(psi~Hab+Depth,p~1),data=fico,type="so")
mod7_fico<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=fico,type="so")
mod8_fico<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=fico,type="so")
mod9_fico<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=fico,type="so")
mod10_fico<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=fico,type="so")
mod11_fico<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=fico,type="so")
mod12_fico<-occMod(model=list(psi~1,p~Effort),data=fico,type="so")
mod13_fico<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=fico,type="so")
mod14_fico<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=fico,type="so")
mod15_fico<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=fico,type="so")
mod16_fico<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=fico,type="so")
mod17_fico<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=fico,type="so")
mod18_fico<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=fico,type="so")
mod19_fico<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=fico,type="so")
mod20_fico<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=fico,type="so")

fico_models<-list(mod1_fico,mod2_fico,mod3_fico,mod4_fico,mod5_fico,mod6_fico,mod7_fico,mod8_fico,mod9_fico,mod10_fico,mod11_fico,mod12_fico,mod13_fico,mod14_fico,mod15_fico,mod16_fico,mod17_fico,mod18_fico,mod19_fico,mod20_fico)
fico_results<-createAicTable(fico_models)
summary(fico_results)
capture.output(fico_results,file="mhi_fico.txt")

write.table((fico_results[["table"]]),file = "mhi_fico_AICTable.csv",sep = ",")

fico.psi.ma<-modAvg(aic.tab=fico_results,param="psi",index = 1:nrow(fico_results$table),conf = 0.95,predict = F,global_mhi)
fico.p.ma<-modAvg(aic.tab=fico_results,param="p",index = 1:nrow(fico_results$table),conf = 0.95,predict = F,global_mhi)

write.table(fico.psi.ma,file="mhi_fico_psi.csv",sep=",")
write.table(fico.p.ma,file="mhi_fico_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/FILE")
getwd()

file_count<-read.csv("FILE_count.csv")

file_count<-data.frame(file_count,row.names = 1)

file<-createPao(data=file_count,unitcov=hab,survcov=obs)

is.pao(file)

names(file)
class(file)

file$unitcov
file$survcov

mod1_file<-occMod(model=list(psi~1,p~1),data=file,type="so")
mod2_file<-occMod(model=list(psi~Lat,p~1),data=file,type="so")
mod3_file<-occMod(model=list(psi~Long,p~1),data=file,type="so")
mod4_file<-occMod(model=list(psi~Lat+Long,p~1),data=file,type="so")
mod5_file<-occMod(model=list(psi~Hab,p~1),data=file,type="so")
mod6_file<-occMod(model=list(psi~Hab+Depth,p~1),data=file,type="so")
mod7_file<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=file,type="so")
mod8_file<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=file,type="so")
mod9_file<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=file,type="so")
mod10_file<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=file,type="so")
mod11_file<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=file,type="so")
mod12_file<-occMod(model=list(psi~1,p~Effort),data=file,type="so")
mod13_file<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=file,type="so")
mod14_file<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=file,type="so")
mod15_file<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=file,type="so")
mod16_file<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=file,type="so")
mod17_file<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=file,type="so")
mod18_file<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=file,type="so")
mod19_file<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=file,type="so")
mod20_file<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=file,type="so")

file_models<-list(mod1_file,mod2_file,mod3_file,mod4_file,mod5_file,mod6_file,mod7_file,mod8_file,mod9_file,mod10_file,mod11_file,mod12_file,mod13_file,mod14_file,mod15_file,mod16_file,mod17_file,mod18_file,mod19_file,mod20_file)
file_results<-createAicTable(file_models)
summary(file_results)
capture.output(file_results,file="mhi_file.txt")

write.table((file_results[["table"]]),file = "mhi_file_AICTable.csv",sep = ",")

file.psi.ma<-modAvg(aic.tab=file_results,param="psi",index = 1:nrow(file_results$table),conf = 0.95,predict = F,global_mhi)
file.p.ma<-modAvg(aic.tab=file_results,param="p",index = 1:nrow(file_results$table),conf = 0.95,predict = F,global_mhi)

write.table(file.psi.ma,file="mhi_file_psi.csv",sep=",")
write.table(file.p.ma,file="mhi_file_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/FOFL")
getwd()

fofl_count<-read.csv("FOFL_count.csv")

fofl_count<-data.frame(fofl_count,row.names = 1)

fofl<-createPao(data=fofl_count,unitcov=hab,survcov=obs)

is.pao(fofl)

names(fofl)
class(fofl)

fofl$unitcov
fofl$survcov

mod1_fofl<-occMod(model=list(psi~1,p~1),data=fofl,type="so")
mod2_fofl<-occMod(model=list(psi~Lat,p~1),data=fofl,type="so")
mod3_fofl<-occMod(model=list(psi~Long,p~1),data=fofl,type="so")
mod4_fofl<-occMod(model=list(psi~Lat+Long,p~1),data=fofl,type="so")
mod5_fofl<-occMod(model=list(psi~Hab,p~1),data=fofl,type="so")
mod6_fofl<-occMod(model=list(psi~Hab+Depth,p~1),data=fofl,type="so")
mod7_fofl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=fofl,type="so")
mod8_fofl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=fofl,type="so")
mod9_fofl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=fofl,type="so")
mod10_fofl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=fofl,type="so")
mod11_fofl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=fofl,type="so")
mod12_fofl<-occMod(model=list(psi~1,p~Effort),data=fofl,type="so")
mod13_fofl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=fofl,type="so")
mod14_fofl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=fofl,type="so")
mod15_fofl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=fofl,type="so")
mod16_fofl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=fofl,type="so")
mod17_fofl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=fofl,type="so")
mod18_fofl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=fofl,type="so")
mod19_fofl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=fofl,type="so")
mod20_fofl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=fofl,type="so")

fofl_models<-list(mod1_fofl,mod2_fofl,mod3_fofl,mod4_fofl,mod5_fofl,mod6_fofl,mod7_fofl,mod8_fofl,mod9_fofl,mod10_fofl,mod11_fofl,mod12_fofl,mod13_fofl,mod14_fofl,mod15_fofl,mod16_fofl,mod17_fofl,mod18_fofl,mod19_fofl,mod20_fofl)
fofl_results<-createAicTable(fofl_models)
summary(fofl_results)
capture.output(fofl_results,file="mhi_fofl.txt")

write.table((fofl_results[["table"]]),file = "mhi_fofl_AICTable.csv",sep = ",")

fofl.psi.ma<-modAvg(aic.tab=fofl_results,param="psi",index = 1:nrow(fofl_results$table),conf = 0.95,predict = F,global_mhi)
fofl.p.ma<-modAvg(aic.tab=fofl_results,param="p",index = 1:nrow(fofl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(fofl.psi.ma,file="mhi_fofl_psi.csv",sep=",")
write.table(fofl.p.ma,file="mhi_fofl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/FOLO")
getwd()

folo_count<-read.csv("FOLO_count.csv")

folo_count<-data.frame(folo_count,row.names = 1)

folo<-createPao(data=folo_count,unitcov=hab,survcov=obs)

is.pao(folo)

names(folo)
class(folo)

folo$unitcov
folo$survcov

mod1_folo<-occMod(model=list(psi~1,p~1),data=folo,type="so")
mod2_folo<-occMod(model=list(psi~Lat,p~1),data=folo,type="so")
mod3_folo<-occMod(model=list(psi~Long,p~1),data=folo,type="so")
mod4_folo<-occMod(model=list(psi~Lat+Long,p~1),data=folo,type="so")
mod5_folo<-occMod(model=list(psi~Hab,p~1),data=folo,type="so")
mod6_folo<-occMod(model=list(psi~Hab+Depth,p~1),data=folo,type="so")
mod7_folo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=folo,type="so")
mod8_folo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=folo,type="so")
mod9_folo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=folo,type="so")
mod10_folo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=folo,type="so")
mod11_folo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=folo,type="so")
mod12_folo<-occMod(model=list(psi~1,p~Effort),data=folo,type="so")
mod13_folo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=folo,type="so")
mod14_folo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=folo,type="so")
mod15_folo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=folo,type="so")
mod16_folo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=folo,type="so")
mod17_folo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=folo,type="so")
mod18_folo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=folo,type="so")
mod19_folo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=folo,type="so")
mod20_folo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=folo,type="so")

folo_models<-list(mod1_folo,mod2_folo,mod3_folo,mod4_folo,mod5_folo,mod6_folo,mod7_folo,mod8_folo,mod9_folo,mod10_folo,mod11_folo,mod12_folo,mod13_folo,mod14_folo,mod15_folo,mod16_folo,mod17_folo,mod18_folo,mod19_folo,mod20_folo)
folo_results<-createAicTable(folo_models)
summary(folo_results)
capture.output(folo_results,file="mhi_folo.txt")

write.table((folo_results[["table"]]),file = "mhi_folo_AICTable.csv",sep = ",")

folo.psi.ma<-modAvg(aic.tab=folo_results,param="psi",index = 1:nrow(folo_results$table),conf = 0.95,predict = F,global_mhi)
folo.p.ma<-modAvg(aic.tab=folo_results,param="p",index = 1:nrow(folo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(folo.psi.ma,file="mhi_folo_psi.csv",sep=",")
write.table(folo.p.ma,file="mhi_folo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GOAT")
getwd()

goat_count<-read.csv("GOAT_count.csv")

goat_count<-data.frame(goat_count,row.names = 1)

goat<-createPao(data=goat_count,unitcov=hab,survcov=obs)

is.pao(goat)

names(goat)
class(goat)

goat$unitcov
goat$survcov

mod1_goat<-occMod(model=list(psi~1,p~1),data=goat,type="so")
mod2_goat<-occMod(model=list(psi~Lat,p~1),data=goat,type="so")
mod3_goat<-occMod(model=list(psi~Long,p~1),data=goat,type="so")
mod4_goat<-occMod(model=list(psi~Lat+Long,p~1),data=goat,type="so")
mod5_goat<-occMod(model=list(psi~Hab,p~1),data=goat,type="so")
mod6_goat<-occMod(model=list(psi~Hab+Depth,p~1),data=goat,type="so")
mod7_goat<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=goat,type="so")
mod8_goat<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=goat,type="so")
mod9_goat<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=goat,type="so")
mod10_goat<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=goat,type="so")
mod11_goat<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=goat,type="so")
mod12_goat<-occMod(model=list(psi~1,p~Effort),data=goat,type="so")
mod13_goat<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=goat,type="so")
mod14_goat<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=goat,type="so")
mod15_goat<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=goat,type="so")
mod16_goat<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=goat,type="so")
mod17_goat<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=goat,type="so")
mod18_goat<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=goat,type="so")
mod19_goat<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=goat,type="so")
mod20_goat<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=goat,type="so")

goat_models<-list(mod1_goat,mod2_goat,mod3_goat,mod4_goat,mod5_goat,mod6_goat,mod7_goat,mod8_goat,mod9_goat,mod10_goat,mod11_goat,mod12_goat,mod13_goat,mod14_goat,mod15_goat,mod16_goat,mod17_goat,mod18_goat,mod19_goat,mod20_goat)
goat_results<-createAicTable(goat_models)
summary(goat_results)
capture.output(goat_results,file="mhi_goat.txt")

write.table((goat_results[["table"]]),file = "mhi_goat_AICTable.csv",sep = ",")

goat.psi.ma<-modAvg(aic.tab=goat_results,param="psi",index = 1:nrow(goat_results$table),conf = 0.95,predict = F,global_mhi)
goat.p.ma<-modAvg(aic.tab=goat_results,param="p",index = 1:nrow(goat_results$table),conf = 0.95,predict = F,global_mhi)

write.table(goat.psi.ma,file="mhi_goat_psi.csv",sep=",")
write.table(goat.p.ma,file="mhi_goat_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GOBI")
getwd()

gobi_count<-read.csv("GOBI_count.csv")

gobi_count<-data.frame(gobi_count,row.names = 1)

gobi<-createPao(data=gobi_count,unitcov=hab,survcov=obs)

is.pao(gobi)

names(gobi)
class(gobi)

gobi$unitcov
gobi$survcov

mod1_gobi<-occMod(model=list(psi~1,p~1),data=gobi,type="so")
mod2_gobi<-occMod(model=list(psi~Lat,p~1),data=gobi,type="so")
mod3_gobi<-occMod(model=list(psi~Long,p~1),data=gobi,type="so")
mod4_gobi<-occMod(model=list(psi~Lat+Long,p~1),data=gobi,type="so")
mod5_gobi<-occMod(model=list(psi~Hab,p~1),data=gobi,type="so")
mod6_gobi<-occMod(model=list(psi~Hab+Depth,p~1),data=gobi,type="so")
mod7_gobi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gobi,type="so")
mod8_gobi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gobi,type="so")
mod9_gobi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gobi,type="so")
mod10_gobi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gobi,type="so")
mod11_gobi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gobi,type="so")
mod12_gobi<-occMod(model=list(psi~1,p~Effort),data=gobi,type="so")
mod13_gobi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gobi,type="so")
mod14_gobi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gobi,type="so")
mod15_gobi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gobi,type="so")
mod16_gobi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gobi,type="so")
mod17_gobi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gobi,type="so")
mod18_gobi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gobi,type="so")
mod19_gobi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gobi,type="so")
mod20_gobi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gobi,type="so")

gobi_models<-list(mod1_gobi,mod2_gobi,mod3_gobi,mod4_gobi,mod5_gobi,mod6_gobi,mod7_gobi,mod8_gobi,mod9_gobi,mod10_gobi,mod11_gobi,mod12_gobi,mod13_gobi,mod14_gobi,mod15_gobi,mod16_gobi,mod17_gobi,mod18_gobi,mod19_gobi,mod20_gobi)
gobi_results<-createAicTable(gobi_models)
summary(gobi_results)
capture.output(gobi_results,file="mhi_gobi.txt")

write.table((gobi_results[["table"]]),file = "mhi_gobi_AICTable.csv",sep = ",")

gobi.psi.ma<-modAvg(aic.tab=gobi_results,param="psi",index = 1:nrow(gobi_results$table),conf = 0.95,predict = F,global_mhi)
gobi.p.ma<-modAvg(aic.tab=gobi_results,param="p",index = 1:nrow(gobi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gobi.psi.ma,file="mhi_gobi_psi.csv",sep=",")
write.table(gobi.p.ma,file="mhi_gobi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GOVA")
getwd()

gova_count<-read.csv("GOVA_count.csv")

gova_count<-data.frame(gova_count,row.names = 1)

gova<-createPao(data=gova_count,unitcov=hab,survcov=obs)

is.pao(gova)

names(gova)
class(gova)

gova$unitcov
gova$survcov

mod1_gova<-occMod(model=list(psi~1,p~1),data=gova,type="so")
mod2_gova<-occMod(model=list(psi~Lat,p~1),data=gova,type="so")
mod3_gova<-occMod(model=list(psi~Long,p~1),data=gova,type="so")
mod4_gova<-occMod(model=list(psi~Lat+Long,p~1),data=gova,type="so")
mod5_gova<-occMod(model=list(psi~Hab,p~1),data=gova,type="so")
mod6_gova<-occMod(model=list(psi~Hab+Depth,p~1),data=gova,type="so")
mod7_gova<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gova,type="so")
mod8_gova<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gova,type="so")
mod9_gova<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gova,type="so")
mod10_gova<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gova,type="so")
mod11_gova<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gova,type="so")
mod12_gova<-occMod(model=list(psi~1,p~Effort),data=gova,type="so")
mod13_gova<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gova,type="so")
mod14_gova<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gova,type="so")
mod15_gova<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gova,type="so")
mod16_gova<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gova,type="so")
mod17_gova<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gova,type="so")
mod18_gova<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gova,type="so")
mod19_gova<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gova,type="so")
mod20_gova<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gova,type="so")

gova_models<-list(mod1_gova,mod2_gova,mod3_gova,mod4_gova,mod5_gova,mod6_gova,mod7_gova,mod8_gova,mod9_gova,mod10_gova,mod11_gova,mod12_gova,mod13_gova,mod14_gova,mod15_gova,mod16_gova,mod17_gova,mod18_gova,mod19_gova,mod20_gova)
gova_results<-createAicTable(gova_models)
summary(gova_results)
capture.output(gova_results,file="mhi_gova.txt")

write.table((gova_results[["table"]]),file = "mhi_gova_AICTable.csv",sep = ",")

gova.psi.ma<-modAvg(aic.tab=gova_results,param="psi",index = 1:nrow(gova_results$table),conf = 0.95,predict = F,global_mhi)
gova.p.ma<-modAvg(aic.tab=gova_results,param="p",index = 1:nrow(gova_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gova.psi.ma,file="mhi_gova_psi.csv",sep=",")
write.table(gova.p.ma,file="mhi_gova_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GOVI")
getwd()

govi_count<-read.csv("GOVI_count.csv")

govi_count<-data.frame(govi_count,row.names = 1)

govi<-createPao(data=govi_count,unitcov=hab,survcov=obs)

is.pao(govi)

names(govi)
class(govi)

govi$unitcov
govi$survcov

mod1_govi<-occMod(model=list(psi~1,p~1),data=govi,type="so")
mod2_govi<-occMod(model=list(psi~Lat,p~1),data=govi,type="so")
mod3_govi<-occMod(model=list(psi~Long,p~1),data=govi,type="so")
mod4_govi<-occMod(model=list(psi~Lat+Long,p~1),data=govi,type="so")
mod5_govi<-occMod(model=list(psi~Hab,p~1),data=govi,type="so")
mod6_govi<-occMod(model=list(psi~Hab+Depth,p~1),data=govi,type="so")
mod7_govi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=govi,type="so")
mod8_govi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=govi,type="so")
mod9_govi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=govi,type="so")
mod10_govi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=govi,type="so")
mod11_govi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=govi,type="so")
mod12_govi<-occMod(model=list(psi~1,p~Effort),data=govi,type="so")
mod13_govi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=govi,type="so")
mod14_govi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=govi,type="so")
mod15_govi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=govi,type="so")
mod16_govi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=govi,type="so")
mod17_govi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=govi,type="so")
mod18_govi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=govi,type="so")
mod19_govi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=govi,type="so")
mod20_govi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=govi,type="so")

govi_models<-list(mod1_govi,mod2_govi,mod3_govi,mod4_govi,mod5_govi,mod6_govi,mod7_govi,mod8_govi,mod9_govi,mod10_govi,mod11_govi,mod12_govi,mod13_govi,mod14_govi,mod15_govi,mod16_govi,mod17_govi,mod18_govi,mod19_govi,mod20_govi)
govi_results<-createAicTable(govi_models)
summary(govi_results)
capture.output(govi_results,file="mhi_govi.txt")

write.table((govi_results[["table"]]),file = "mhi_govi_AICTable.csv",sep = ",")

govi.psi.ma<-modAvg(aic.tab=govi_results,param="psi",index = 1:nrow(govi_results$table),conf = 0.95,predict = F,global_mhi)
govi.p.ma<-modAvg(aic.tab=govi_results,param="p",index = 1:nrow(govi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(govi.psi.ma,file="mhi_govi_psi.csv",sep=",")
write.table(govi.p.ma,file="mhi_govi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GUCU")
getwd()

gucu_count<-read.csv("GUCU_count.csv")

gucu_count<-data.frame(gucu_count,row.names = 1)

gucu<-createPao(data=gucu_count,unitcov=hab,survcov=obs)

is.pao(gucu)

names(gucu)
class(gucu)

gucu$unitcov
gucu$survcov

mod1_gucu<-occMod(model=list(psi~1,p~1),data=gucu,type="so")
mod2_gucu<-occMod(model=list(psi~Lat,p~1),data=gucu,type="so")
mod3_gucu<-occMod(model=list(psi~Long,p~1),data=gucu,type="so")
mod4_gucu<-occMod(model=list(psi~Lat+Long,p~1),data=gucu,type="so")
mod5_gucu<-occMod(model=list(psi~Hab,p~1),data=gucu,type="so")
mod6_gucu<-occMod(model=list(psi~Hab+Depth,p~1),data=gucu,type="so")
mod7_gucu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gucu,type="so")
mod8_gucu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gucu,type="so")
mod9_gucu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gucu,type="so")
mod10_gucu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gucu,type="so")
mod11_gucu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gucu,type="so")
mod12_gucu<-occMod(model=list(psi~1,p~Effort),data=gucu,type="so")
mod13_gucu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gucu,type="so")
mod14_gucu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gucu,type="so")
mod15_gucu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gucu,type="so")
mod16_gucu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gucu,type="so")
mod17_gucu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gucu,type="so")
mod18_gucu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gucu,type="so")
mod19_gucu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gucu,type="so")
mod20_gucu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gucu,type="so")

gucu_models<-list(mod1_gucu,mod2_gucu,mod3_gucu,mod4_gucu,mod5_gucu,mod6_gucu,mod7_gucu,mod8_gucu,mod9_gucu,mod10_gucu,mod11_gucu,mod12_gucu,mod13_gucu,mod14_gucu,mod15_gucu,mod16_gucu,mod17_gucu,mod18_gucu,mod19_gucu,mod20_gucu)
gucu_results<-createAicTable(gucu_models)
summary(gucu_results)
capture.output(gucu_results,file="mhi_gucu.txt")

write.table((gucu_results[["table"]]),file = "mhi_gucu_AICTable.csv",sep = ",")

gucu.psi.ma<-modAvg(aic.tab=gucu_results,param="psi",index = 1:nrow(gucu_results$table),conf = 0.95,predict = F,global_mhi)
gucu.p.ma<-modAvg(aic.tab=gucu_results,param="p",index = 1:nrow(gucu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gucu.psi.ma,file="mhi_gucu_psi.csv",sep=",")
write.table(gucu.p.ma,file="mhi_gucu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYEU")
getwd()

gyeu_count<-read.csv("GYEU_count.csv")

gyeu_count<-data.frame(gyeu_count,row.names = 1)

gyeu<-createPao(data=gyeu_count,unitcov=hab,survcov=obs)

is.pao(gyeu)

names(gyeu)
class(gyeu)

gyeu$unitcov
gyeu$survcov

mod1_gyeu<-occMod(model=list(psi~1,p~1),data=gyeu,type="so")
mod2_gyeu<-occMod(model=list(psi~Lat,p~1),data=gyeu,type="so")
mod3_gyeu<-occMod(model=list(psi~Long,p~1),data=gyeu,type="so")
mod4_gyeu<-occMod(model=list(psi~Lat+Long,p~1),data=gyeu,type="so")
mod5_gyeu<-occMod(model=list(psi~Hab,p~1),data=gyeu,type="so")
mod6_gyeu<-occMod(model=list(psi~Hab+Depth,p~1),data=gyeu,type="so")
mod7_gyeu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gyeu,type="so")
mod8_gyeu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gyeu,type="so")
mod9_gyeu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gyeu,type="so")
mod10_gyeu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyeu,type="so")
mod11_gyeu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyeu,type="so")
mod12_gyeu<-occMod(model=list(psi~1,p~Effort),data=gyeu,type="so")
mod13_gyeu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyeu,type="so")
mod14_gyeu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gyeu,type="so")
mod15_gyeu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gyeu,type="so")
mod16_gyeu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyeu,type="so")
mod17_gyeu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gyeu,type="so")
mod18_gyeu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyeu,type="so")
mod19_gyeu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyeu,type="so")
mod20_gyeu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gyeu,type="so")

gyeu_models<-list(mod1_gyeu,mod2_gyeu,mod3_gyeu,mod4_gyeu,mod5_gyeu,mod6_gyeu,mod7_gyeu,mod8_gyeu,mod9_gyeu,mod10_gyeu,mod11_gyeu,mod12_gyeu,mod13_gyeu,mod14_gyeu,mod15_gyeu,mod16_gyeu,mod17_gyeu,mod18_gyeu,mod19_gyeu,mod20_gyeu)
gyeu_results<-createAicTable(gyeu_models)
summary(gyeu_results)
capture.output(gyeu_results,file="mhi_gyeu.txt")

write.table((gyeu_results[["table"]]),file = "mhi_gyeu_AICTable.csv",sep = ",")

gyeu.psi.ma<-modAvg(aic.tab=gyeu_results,param="psi",index = 1:nrow(gyeu_results$table),conf = 0.95,predict = F,global_mhi)
gyeu.p.ma<-modAvg(aic.tab=gyeu_results,param="p",index = 1:nrow(gyeu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gyeu.psi.ma,file="mhi_gyeu_psi.csv",sep=",")
write.table(gyeu.p.ma,file="mhi_gyeu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYFL")
getwd()

gyfl_count<-read.csv("GYFL_count.csv")

gyfl_count<-data.frame(gyfl_count,row.names = 1)

gyfl<-createPao(data=gyfl_count,unitcov=hab,survcov=obs)

is.pao(gyfl)

names(gyfl)
class(gyfl)

gyfl$unitcov
gyfl$survcov

mod1_gyfl<-occMod(model=list(psi~1,p~1),data=gyfl,type="so")
mod2_gyfl<-occMod(model=list(psi~Lat,p~1),data=gyfl,type="so")
mod3_gyfl<-occMod(model=list(psi~Long,p~1),data=gyfl,type="so")
mod4_gyfl<-occMod(model=list(psi~Lat+Long,p~1),data=gyfl,type="so")
mod5_gyfl<-occMod(model=list(psi~Hab,p~1),data=gyfl,type="so")
mod6_gyfl<-occMod(model=list(psi~Hab+Depth,p~1),data=gyfl,type="so")
mod7_gyfl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gyfl,type="so")
mod8_gyfl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gyfl,type="so")
mod9_gyfl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gyfl,type="so")
mod10_gyfl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyfl,type="so")
mod11_gyfl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyfl,type="so")
mod12_gyfl<-occMod(model=list(psi~1,p~Effort),data=gyfl,type="so")
mod13_gyfl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyfl,type="so")
mod14_gyfl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gyfl,type="so")
mod15_gyfl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gyfl,type="so")
mod16_gyfl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyfl,type="so")
mod17_gyfl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gyfl,type="so")
mod18_gyfl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyfl,type="so")
mod19_gyfl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyfl,type="so")
mod20_gyfl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gyfl,type="so")

gyfl_models<-list(mod1_gyfl,mod2_gyfl,mod3_gyfl,mod4_gyfl,mod5_gyfl,mod6_gyfl,mod7_gyfl,mod8_gyfl,mod9_gyfl,mod10_gyfl,mod11_gyfl,mod12_gyfl,mod13_gyfl,mod14_gyfl,mod15_gyfl,mod16_gyfl,mod17_gyfl,mod18_gyfl,mod19_gyfl,mod20_gyfl)
gyfl_results<-createAicTable(gyfl_models)
summary(gyfl_results)
capture.output(gyfl_results,file="mhi_gyfl.txt")

write.table((gyfl_results[["table"]]),file = "mhi_gyfl_AICTable.csv",sep = ",")

gyfl.psi.ma<-modAvg(aic.tab=gyfl_results,param="psi",index = 1:nrow(gyfl_results$table),conf = 0.95,predict = F,global_mhi)
gyfl.p.ma<-modAvg(aic.tab=gyfl_results,param="p",index = 1:nrow(gyfl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gyfl.psi.ma,file="mhi_gyfl_psi.csv",sep=",")
write.table(gyfl.p.ma,file="mhi_gyfl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYJA")
getwd()

gyja_count<-read.csv("GYJA_count.csv")

gyja_count<-data.frame(gyja_count,row.names = 1)

gyja<-createPao(data=gyja_count,unitcov=hab,survcov=obs)

is.pao(gyja)

names(gyja)
class(gyja)

gyja$unitcov
gyja$survcov

mod1_gyja<-occMod(model=list(psi~1,p~1),data=gyja,type="so")
mod2_gyja<-occMod(model=list(psi~Lat,p~1),data=gyja,type="so")
mod3_gyja<-occMod(model=list(psi~Long,p~1),data=gyja,type="so")
mod4_gyja<-occMod(model=list(psi~Lat+Long,p~1),data=gyja,type="so")
mod5_gyja<-occMod(model=list(psi~Hab,p~1),data=gyja,type="so")
mod6_gyja<-occMod(model=list(psi~Hab+Depth,p~1),data=gyja,type="so")
mod7_gyja<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gyja,type="so")
mod8_gyja<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gyja,type="so")
mod9_gyja<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gyja,type="so")
mod10_gyja<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyja,type="so")
mod11_gyja<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyja,type="so")
mod12_gyja<-occMod(model=list(psi~1,p~Effort),data=gyja,type="so")
mod13_gyja<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyja,type="so")
mod14_gyja<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gyja,type="so")
mod15_gyja<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gyja,type="so")
mod16_gyja<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyja,type="so")
mod17_gyja<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gyja,type="so")
mod18_gyja<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyja,type="so")
mod19_gyja<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyja,type="so")
mod20_gyja<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gyja,type="so")

gyja_models<-list(mod1_gyja,mod2_gyja,mod3_gyja,mod4_gyja,mod5_gyja,mod6_gyja,mod7_gyja,mod8_gyja,mod9_gyja,mod10_gyja,mod11_gyja,mod12_gyja,mod13_gyja,mod14_gyja,mod15_gyja,mod16_gyja,mod17_gyja,mod18_gyja,mod19_gyja,mod20_gyja)
gyja_results<-createAicTable(gyja_models)
summary(gyja_results)
capture.output(gyja_results,file="mhi_gyja.txt")

write.table((gyja_results[["table"]]),file = "mhi_gyja_AICTable.csv",sep = ",")

gyja.psi.ma<-modAvg(aic.tab=gyja_results,param="psi",index = 1:nrow(gyja_results$table),conf = 0.95,predict = F,global_mhi)
gyja.p.ma<-modAvg(aic.tab=gyja_results,param="p",index = 1:nrow(gyja_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gyja.psi.ma,file="mhi_gyja_psi.csv",sep=",")
write.table(gyja.p.ma,file="mhi_gyja_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYME")
getwd()

gyme_count<-read.csv("GYME_count.csv")

gyme_count<-data.frame(gyme_count,row.names = 1)

gyme<-createPao(data=gyme_count,unitcov=hab,survcov=obs)

is.pao(gyme)

names(gyme)
class(gyme)

gyme$unitcov
gyme$survcov

mod1_gyme<-occMod(model=list(psi~1,p~1),data=gyme,type="so")
mod2_gyme<-occMod(model=list(psi~Lat,p~1),data=gyme,type="so")
mod3_gyme<-occMod(model=list(psi~Long,p~1),data=gyme,type="so")
mod4_gyme<-occMod(model=list(psi~Lat+Long,p~1),data=gyme,type="so")
mod5_gyme<-occMod(model=list(psi~Hab,p~1),data=gyme,type="so")
mod6_gyme<-occMod(model=list(psi~Hab+Depth,p~1),data=gyme,type="so")
mod7_gyme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gyme,type="so")
mod8_gyme<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gyme,type="so")
mod9_gyme<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gyme,type="so")
mod10_gyme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyme,type="so")
mod11_gyme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyme,type="so")
mod12_gyme<-occMod(model=list(psi~1,p~Effort),data=gyme,type="so")
mod13_gyme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyme,type="so")
mod14_gyme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gyme,type="so")
mod15_gyme<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gyme,type="so")
mod16_gyme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyme,type="so")
mod17_gyme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gyme,type="so")
mod18_gyme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyme,type="so")
mod19_gyme<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyme,type="so")
mod20_gyme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gyme,type="so")

gyme_models<-list(mod1_gyme,mod2_gyme,mod3_gyme,mod4_gyme,mod5_gyme,mod6_gyme,mod7_gyme,mod8_gyme,mod9_gyme,mod10_gyme,mod11_gyme,mod12_gyme,mod13_gyme,mod14_gyme,mod15_gyme,mod16_gyme,mod17_gyme,mod18_gyme,mod19_gyme,mod20_gyme)
gyme_results<-createAicTable(gyme_models)
summary(gyme_results)
capture.output(gyme_results,file="mhi_gyme.txt")

write.table((gyme_results[["table"]]),file = "mhi_gyme_AICTable.csv",sep = ",")

gyme.psi.ma<-modAvg(aic.tab=gyme_results,param="psi",index = 1:nrow(gyme_results$table),conf = 0.95,predict = F,global_mhi)
gyme.p.ma<-modAvg(aic.tab=gyme_results,param="p",index = 1:nrow(gyme_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gyme.psi.ma,file="mhi_gyme_psi.csv",sep=",")
write.table(gyme.p.ma,file="mhi_gyme_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYMT")
getwd()

gymt_count<-read.csv("GYMT_count.csv")

gymt_count<-data.frame(gymt_count,row.names = 1)

gymt<-createPao(data=gymt_count,unitcov=hab,survcov=obs)

is.pao(gymt)

names(gymt)
class(gymt)

gymt$unitcov
gymt$survcov

mod1_gymt<-occMod(model=list(psi~1,p~1),data=gymt,type="so")
mod2_gymt<-occMod(model=list(psi~Lat,p~1),data=gymt,type="so")
mod3_gymt<-occMod(model=list(psi~Long,p~1),data=gymt,type="so")
mod4_gymt<-occMod(model=list(psi~Lat+Long,p~1),data=gymt,type="so")
mod5_gymt<-occMod(model=list(psi~Hab,p~1),data=gymt,type="so")
mod6_gymt<-occMod(model=list(psi~Hab+Depth,p~1),data=gymt,type="so")
mod7_gymt<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gymt,type="so")
mod8_gymt<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gymt,type="so")
mod9_gymt<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gymt,type="so")
mod10_gymt<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gymt,type="so")
mod11_gymt<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gymt,type="so")
mod12_gymt<-occMod(model=list(psi~1,p~Effort),data=gymt,type="so")
mod13_gymt<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gymt,type="so")
mod14_gymt<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gymt,type="so")
mod15_gymt<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gymt,type="so")
mod16_gymt<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gymt,type="so")
mod17_gymt<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gymt,type="so")
mod18_gymt<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gymt,type="so")
mod19_gymt<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gymt,type="so")
mod20_gymt<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gymt,type="so")

gymt_models<-list(mod1_gymt,mod2_gymt,mod3_gymt,mod4_gymt,mod5_gymt,mod6_gymt,mod7_gymt,mod8_gymt,mod9_gymt,mod10_gymt,mod11_gymt,mod12_gymt,mod13_gymt,mod14_gymt,mod15_gymt,mod16_gymt,mod17_gymt,mod18_gymt,mod19_gymt,mod20_gymt)
gymt_results<-createAicTable(gymt_models)
summary(gymt_results)
capture.output(gymt_results,file="mhi_gymt.txt")

write.table((gymt_results[["table"]]),file = "mhi_gymt_AICTable.csv",sep = ",")

gymt.psi.ma<-modAvg(aic.tab=gymt_results,param="psi",index = 1:nrow(gymt_results$table),conf = 0.95,predict = F,global_mhi)
gymt.p.ma<-modAvg(aic.tab=gymt_results,param="p",index = 1:nrow(gymt_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gymt.psi.ma,file="mhi_gymt_psi.csv",sep=",")
write.table(gymt.p.ma,file="mhi_gymt_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYRU")
getwd()

gyru_count<-read.csv("GYRU_count.csv")

gyru_count<-data.frame(gyru_count,row.names = 1)

gyru<-createPao(data=gyru_count,unitcov=hab,survcov=obs)

is.pao(gyru)

names(gyru)
class(gyru)

gyru$unitcov
gyru$survcov

mod1_gyru<-occMod(model=list(psi~1,p~1),data=gyru,type="so")
mod2_gyru<-occMod(model=list(psi~Lat,p~1),data=gyru,type="so")
mod3_gyru<-occMod(model=list(psi~Long,p~1),data=gyru,type="so")
mod4_gyru<-occMod(model=list(psi~Lat+Long,p~1),data=gyru,type="so")
mod5_gyru<-occMod(model=list(psi~Hab,p~1),data=gyru,type="so")
mod6_gyru<-occMod(model=list(psi~Hab+Depth,p~1),data=gyru,type="so")
mod7_gyru<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gyru,type="so")
mod8_gyru<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gyru,type="so")
mod9_gyru<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gyru,type="so")
mod10_gyru<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyru,type="so")
mod11_gyru<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyru,type="so")
mod12_gyru<-occMod(model=list(psi~1,p~Effort),data=gyru,type="so")
mod13_gyru<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyru,type="so")
mod14_gyru<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gyru,type="so")
mod15_gyru<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gyru,type="so")
mod16_gyru<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyru,type="so")
mod17_gyru<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gyru,type="so")
mod18_gyru<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyru,type="so")
mod19_gyru<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyru,type="so")
mod20_gyru<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gyru,type="so")

gyru_models<-list(mod1_gyru,mod2_gyru,mod3_gyru,mod4_gyru,mod5_gyru,mod6_gyru,mod7_gyru,mod8_gyru,mod9_gyru,mod10_gyru,mod11_gyru,mod12_gyru,mod13_gyru,mod14_gyru,mod15_gyru,mod16_gyru,mod17_gyru,mod18_gyru,mod19_gyru,mod20_gyru)
gyru_results<-createAicTable(gyru_models)
summary(gyru_results)
capture.output(gyru_results,file="mhi_gyru.txt")

write.table((gyru_results[["table"]]),file = "mhi_gyru_AICTable.csv",sep = ",")

gyru.psi.ma<-modAvg(aic.tab=gyru_results,param="psi",index = 1:nrow(gyru_results$table),conf = 0.95,predict = F,global_mhi)
gyru.p.ma<-modAvg(aic.tab=gyru_results,param="p",index = 1:nrow(gyru_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gyru.psi.ma,file="mhi_gyru_psi.csv",sep=",")
write.table(gyru.p.ma,file="mhi_gyru_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYSP")
getwd()

gysp_count<-read.csv("GYSP_count.csv")

gysp_count<-data.frame(gysp_count,row.names = 1)

gysp<-createPao(data=gysp_count,unitcov=hab,survcov=obs)

is.pao(gysp)

names(gysp)
class(gysp)

gysp$unitcov
gysp$survcov

mod1_gysp<-occMod(model=list(psi~1,p~1),data=gysp,type="so")
mod2_gysp<-occMod(model=list(psi~Lat,p~1),data=gysp,type="so")
mod3_gysp<-occMod(model=list(psi~Long,p~1),data=gysp,type="so")
mod4_gysp<-occMod(model=list(psi~Lat+Long,p~1),data=gysp,type="so")
mod5_gysp<-occMod(model=list(psi~Hab,p~1),data=gysp,type="so")
mod6_gysp<-occMod(model=list(psi~Hab+Depth,p~1),data=gysp,type="so")
mod7_gysp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gysp,type="so")
mod8_gysp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gysp,type="so")
mod9_gysp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gysp,type="so")
mod10_gysp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gysp,type="so")
mod11_gysp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gysp,type="so")
mod12_gysp<-occMod(model=list(psi~1,p~Effort),data=gysp,type="so")
mod13_gysp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gysp,type="so")
mod14_gysp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gysp,type="so")
mod15_gysp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gysp,type="so")
mod16_gysp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gysp,type="so")
mod17_gysp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gysp,type="so")
mod18_gysp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gysp,type="so")
mod19_gysp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gysp,type="so")
mod20_gysp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gysp,type="so")

gysp_models<-list(mod1_gysp,mod2_gysp,mod3_gysp,mod4_gysp,mod5_gysp,mod6_gysp,mod7_gysp,mod8_gysp,mod9_gysp,mod10_gysp,mod11_gysp,mod12_gysp,mod13_gysp,mod14_gysp,mod15_gysp,mod16_gysp,mod17_gysp,mod18_gysp,mod19_gysp,mod20_gysp)
gysp_results<-createAicTable(gysp_models)
summary(gysp_results)
capture.output(gysp_results,file="mhi_gysp.txt")

write.table((gysp_results[["table"]]),file = "mhi_gysp_AICTable.csv",sep = ",")

gysp.psi.ma<-modAvg(aic.tab=gysp_results,param="psi",index = 1:nrow(gysp_results$table),conf = 0.95,predict = F,global_mhi)
gysp.p.ma<-modAvg(aic.tab=gysp_results,param="p",index = 1:nrow(gysp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gysp.psi.ma,file="mhi_gysp_psi.csv",sep=",")
write.table(gysp.p.ma,file="mhi_gysp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYST")
getwd()

gyst_count<-read.csv("GYST_count.csv")

gyst_count<-data.frame(gyst_count,row.names = 1)

gyst<-createPao(data=gyst_count,unitcov=hab,survcov=obs)

is.pao(gyst)

names(gyst)
class(gyst)

gyst$unitcov
gyst$survcov

mod1_gyst<-occMod(model=list(psi~1,p~1),data=gyst,type="so")
mod2_gyst<-occMod(model=list(psi~Lat,p~1),data=gyst,type="so")
mod3_gyst<-occMod(model=list(psi~Long,p~1),data=gyst,type="so")
mod4_gyst<-occMod(model=list(psi~Lat+Long,p~1),data=gyst,type="so")
mod5_gyst<-occMod(model=list(psi~Hab,p~1),data=gyst,type="so")
mod6_gyst<-occMod(model=list(psi~Hab+Depth,p~1),data=gyst,type="so")
mod7_gyst<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gyst,type="so")
mod8_gyst<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gyst,type="so")
mod9_gyst<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gyst,type="so")
mod10_gyst<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyst,type="so")
mod11_gyst<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyst,type="so")
mod12_gyst<-occMod(model=list(psi~1,p~Effort),data=gyst,type="so")
mod13_gyst<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyst,type="so")
mod14_gyst<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gyst,type="so")
mod15_gyst<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gyst,type="so")
mod16_gyst<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyst,type="so")
mod17_gyst<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gyst,type="so")
mod18_gyst<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyst,type="so")
mod19_gyst<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyst,type="so")
mod20_gyst<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gyst,type="so")

gyst_models<-list(mod1_gyst,mod2_gyst,mod3_gyst,mod4_gyst,mod5_gyst,mod6_gyst,mod7_gyst,mod8_gyst,mod9_gyst,mod10_gyst,mod11_gyst,mod12_gyst,mod13_gyst,mod14_gyst,mod15_gyst,mod16_gyst,mod17_gyst,mod18_gyst,mod19_gyst,mod20_gyst)
gyst_results<-createAicTable(gyst_models)
summary(gyst_results)
capture.output(gyst_results,file="mhi_gyst.txt")

write.table((gyst_results[["table"]]),file = "mhi_gyst_AICTable.csv",sep = ",")

gyst.psi.ma<-modAvg(aic.tab=gyst_results,param="psi",index = 1:nrow(gyst_results$table),conf = 0.95,predict = F,global_mhi)
gyst.p.ma<-modAvg(aic.tab=gyst_results,param="p",index = 1:nrow(gyst_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gyst.psi.ma,file="mhi_gyst_psi.csv",sep=",")
write.table(gyst.p.ma,file="mhi_gyst_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYUN")
getwd()

gyun_count<-read.csv("GYUN_count.csv")

gyun_count<-data.frame(gyun_count,row.names = 1)

gyun<-createPao(data=gyun_count,unitcov=hab,survcov=obs)

is.pao(gyun)

names(gyun)
class(gyun)

gyun$unitcov
gyun$survcov

mod1_gyun<-occMod(model=list(psi~1,p~1),data=gyun,type="so")
mod2_gyun<-occMod(model=list(psi~Lat,p~1),data=gyun,type="so")
mod3_gyun<-occMod(model=list(psi~Long,p~1),data=gyun,type="so")
mod4_gyun<-occMod(model=list(psi~Lat+Long,p~1),data=gyun,type="so")
mod5_gyun<-occMod(model=list(psi~Hab,p~1),data=gyun,type="so")
mod6_gyun<-occMod(model=list(psi~Hab+Depth,p~1),data=gyun,type="so")
mod7_gyun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gyun,type="so")
mod8_gyun<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gyun,type="so")
mod9_gyun<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gyun,type="so")
mod10_gyun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyun,type="so")
mod11_gyun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyun,type="so")
mod12_gyun<-occMod(model=list(psi~1,p~Effort),data=gyun,type="so")
mod13_gyun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyun,type="so")
mod14_gyun<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gyun,type="so")
mod15_gyun<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gyun,type="so")
mod16_gyun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyun,type="so")
mod17_gyun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gyun,type="so")
mod18_gyun<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyun,type="so")
mod19_gyun<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyun,type="so")
mod20_gyun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gyun,type="so")

gyun_models<-list(mod1_gyun,mod2_gyun,mod3_gyun,mod4_gyun,mod5_gyun,mod6_gyun,mod7_gyun,mod8_gyun,mod9_gyun,mod10_gyun,mod11_gyun,mod12_gyun,mod13_gyun,mod14_gyun,mod15_gyun,mod16_gyun,mod17_gyun,mod18_gyun,mod19_gyun,mod20_gyun)
gyun_results<-createAicTable(gyun_models)
summary(gyun_results)
capture.output(gyun_results,file="mhi_gyun.txt")

write.table((gyun_results[["table"]]),file = "mhi_gyun_AICTable.csv",sep = ",")

gyun.psi.ma<-modAvg(aic.tab=gyun_results,param="psi",index = 1:nrow(gyun_results$table),conf = 0.95,predict = F,global_mhi)
gyun.p.ma<-modAvg(aic.tab=gyun_results,param="p",index = 1:nrow(gyun_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gyun.psi.ma,file="mhi_gyun_psi.csv",sep=",")
write.table(gyun.p.ma,file="mhi_gyun_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/GYZE")
getwd()

gyze_count<-read.csv("GYZE_count.csv")

gyze_count<-data.frame(gyze_count,row.names = 1)

gyze<-createPao(data=gyze_count,unitcov=hab,survcov=obs)

is.pao(gyze)

names(gyze)
class(gyze)

gyze$unitcov
gyze$survcov

mod1_gyze<-occMod(model=list(psi~1,p~1),data=gyze,type="so")
mod2_gyze<-occMod(model=list(psi~Lat,p~1),data=gyze,type="so")
mod3_gyze<-occMod(model=list(psi~Long,p~1),data=gyze,type="so")
mod4_gyze<-occMod(model=list(psi~Lat+Long,p~1),data=gyze,type="so")
mod5_gyze<-occMod(model=list(psi~Hab,p~1),data=gyze,type="so")
mod6_gyze<-occMod(model=list(psi~Hab+Depth,p~1),data=gyze,type="so")
mod7_gyze<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=gyze,type="so")
mod8_gyze<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=gyze,type="so")
mod9_gyze<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=gyze,type="so")
mod10_gyze<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyze,type="so")
mod11_gyze<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyze,type="so")
mod12_gyze<-occMod(model=list(psi~1,p~Effort),data=gyze,type="so")
mod13_gyze<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyze,type="so")
mod14_gyze<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=gyze,type="so")
mod15_gyze<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=gyze,type="so")
mod16_gyze<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=gyze,type="so")
mod17_gyze<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=gyze,type="so")
mod18_gyze<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=gyze,type="so")
mod19_gyze<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=gyze,type="so")
mod20_gyze<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=gyze,type="so")

gyze_models<-list(mod1_gyze,mod2_gyze,mod3_gyze,mod4_gyze,mod5_gyze,mod6_gyze,mod7_gyze,mod8_gyze,mod9_gyze,mod10_gyze,mod11_gyze,mod12_gyze,mod13_gyze,mod14_gyze,mod15_gyze,mod16_gyze,mod17_gyze,mod18_gyze,mod19_gyze,mod20_gyze)
gyze_results<-createAicTable(gyze_models)
summary(gyze_results)
capture.output(gyze_results,file="mhi_gyze.txt")

write.table((gyze_results[["table"]]),file = "mhi_gyze_AICTable.csv",sep = ",")

gyze.psi.ma<-modAvg(aic.tab=gyze_results,param="psi",index = 1:nrow(gyze_results$table),conf = 0.95,predict = F,global_mhi)
gyze.p.ma<-modAvg(aic.tab=gyze_results,param="p",index = 1:nrow(gyze_results$table),conf = 0.95,predict = F,global_mhi)

write.table(gyze.psi.ma,file="mhi_gyze_psi.csv",sep=",")
write.table(gyze.p.ma,file="mhi_gyze_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/HAOR")
getwd()

haor_count<-read.csv("HAOR_count.csv")

haor_count<-data.frame(haor_count,row.names = 1)

haor<-createPao(data=haor_count,unitcov=hab,survcov=obs)

is.pao(haor)

names(haor)
class(haor)

haor$unitcov
haor$survcov

mod1_haor<-occMod(model=list(psi~1,p~1),data=haor,type="so")
mod2_haor<-occMod(model=list(psi~Lat,p~1),data=haor,type="so")
mod3_haor<-occMod(model=list(psi~Long,p~1),data=haor,type="so")
mod4_haor<-occMod(model=list(psi~Lat+Long,p~1),data=haor,type="so")
mod5_haor<-occMod(model=list(psi~Hab,p~1),data=haor,type="so")
mod6_haor<-occMod(model=list(psi~Hab+Depth,p~1),data=haor,type="so")
mod7_haor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=haor,type="so")
mod8_haor<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=haor,type="so")
mod9_haor<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=haor,type="so")
mod10_haor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=haor,type="so")
mod11_haor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=haor,type="so")
mod12_haor<-occMod(model=list(psi~1,p~Effort),data=haor,type="so")
mod13_haor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=haor,type="so")
mod14_haor<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=haor,type="so")
mod15_haor<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=haor,type="so")
mod16_haor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=haor,type="so")
mod17_haor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=haor,type="so")
mod18_haor<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=haor,type="so")
mod19_haor<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=haor,type="so")
mod20_haor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=haor,type="so")

haor_models<-list(mod1_haor,mod2_haor,mod3_haor,mod4_haor,mod5_haor,mod6_haor,mod7_haor,mod8_haor,mod9_haor,mod10_haor,mod11_haor,mod12_haor,mod13_haor,mod14_haor,mod15_haor,mod16_haor,mod17_haor,mod18_haor,mod19_haor,mod20_haor)
haor_results<-createAicTable(haor_models)
summary(haor_results)
capture.output(haor_results,file="mhi_haor.txt")

write.table((haor_results[["table"]]),file = "mhi_haor_AICTable.csv",sep = ",")

haor.psi.ma<-modAvg(aic.tab=haor_results,param="psi",index = 1:nrow(haor_results$table),conf = 0.95,predict = F,global_mhi)
haor.p.ma<-modAvg(aic.tab=haor_results,param="p",index = 1:nrow(haor_results$table),conf = 0.95,predict = F,global_mhi)

write.table(haor.psi.ma,file="mhi_haor_psi.csv",sep=",")
write.table(haor.p.ma,file="mhi_haor_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/HECR")
getwd()

hecr_count<-read.csv("HECR_count.csv")

hecr_count<-data.frame(hecr_count,row.names = 1)

hecr<-createPao(data=hecr_count,unitcov=hab,survcov=obs)

is.pao(hecr)

names(hecr)
class(hecr)

hecr$unitcov
hecr$survcov

mod1_hecr<-occMod(model=list(psi~1,p~1),data=hecr,type="so")
mod2_hecr<-occMod(model=list(psi~Lat,p~1),data=hecr,type="so")
mod3_hecr<-occMod(model=list(psi~Long,p~1),data=hecr,type="so")
mod4_hecr<-occMod(model=list(psi~Lat+Long,p~1),data=hecr,type="so")
mod5_hecr<-occMod(model=list(psi~Hab,p~1),data=hecr,type="so")
mod6_hecr<-occMod(model=list(psi~Hab+Depth,p~1),data=hecr,type="so")
mod7_hecr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=hecr,type="so")
mod8_hecr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=hecr,type="so")
mod9_hecr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=hecr,type="so")
mod10_hecr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=hecr,type="so")
mod11_hecr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=hecr,type="so")
mod12_hecr<-occMod(model=list(psi~1,p~Effort),data=hecr,type="so")
mod13_hecr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=hecr,type="so")
mod14_hecr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=hecr,type="so")
mod15_hecr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=hecr,type="so")
mod16_hecr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=hecr,type="so")
mod17_hecr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=hecr,type="so")
mod18_hecr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=hecr,type="so")
mod19_hecr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=hecr,type="so")
mod20_hecr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=hecr,type="so")

hecr_models<-list(mod1_hecr,mod2_hecr,mod3_hecr,mod4_hecr,mod5_hecr,mod6_hecr,mod7_hecr,mod8_hecr,mod9_hecr,mod10_hecr,mod11_hecr,mod12_hecr,mod13_hecr,mod14_hecr,mod15_hecr,mod16_hecr,mod17_hecr,mod18_hecr,mod19_hecr,mod20_hecr)
hecr_results<-createAicTable(hecr_models)
summary(hecr_results)
capture.output(hecr_results,file="mhi_hecr.txt")

write.table((hecr_results[["table"]]),file = "mhi_hecr_AICTable.csv",sep = ",")

hecr.psi.ma<-modAvg(aic.tab=hecr_results,param="psi",index = 1:nrow(hecr_results$table),conf = 0.95,predict = F,global_mhi)
hecr.p.ma<-modAvg(aic.tab=hecr_results,param="p",index = 1:nrow(hecr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(hecr.psi.ma,file="mhi_hecr_psi.csv",sep=",")
write.table(hecr.p.ma,file="mhi_hecr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/HEDI")
getwd()

hedi_count<-read.csv("HEDI_count.csv")

hedi_count<-data.frame(hedi_count,row.names = 1)

hedi<-createPao(data=hedi_count,unitcov=hab,survcov=obs)

is.pao(hedi)

names(hedi)
class(hedi)

hedi$unitcov
hedi$survcov

mod1_hedi<-occMod(model=list(psi~1,p~1),data=hedi,type="so")
mod2_hedi<-occMod(model=list(psi~Lat,p~1),data=hedi,type="so")
mod3_hedi<-occMod(model=list(psi~Long,p~1),data=hedi,type="so")
mod4_hedi<-occMod(model=list(psi~Lat+Long,p~1),data=hedi,type="so")
mod5_hedi<-occMod(model=list(psi~Hab,p~1),data=hedi,type="so")
mod6_hedi<-occMod(model=list(psi~Hab+Depth,p~1),data=hedi,type="so")
mod7_hedi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=hedi,type="so")
mod8_hedi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=hedi,type="so")
mod9_hedi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=hedi,type="so")
mod10_hedi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=hedi,type="so")
mod11_hedi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=hedi,type="so")
mod12_hedi<-occMod(model=list(psi~1,p~Effort),data=hedi,type="so")
mod13_hedi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=hedi,type="so")
mod14_hedi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=hedi,type="so")
mod15_hedi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=hedi,type="so")
mod16_hedi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=hedi,type="so")
mod17_hedi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=hedi,type="so")
mod18_hedi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=hedi,type="so")
mod19_hedi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=hedi,type="so")
mod20_hedi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=hedi,type="so")

hedi_models<-list(mod1_hedi,mod2_hedi,mod3_hedi,mod4_hedi,mod5_hedi,mod6_hedi,mod7_hedi,mod8_hedi,mod9_hedi,mod10_hedi,mod11_hedi,mod12_hedi,mod13_hedi,mod14_hedi,mod15_hedi,mod16_hedi,mod17_hedi,mod18_hedi,mod19_hedi,mod20_hedi)
hedi_results<-createAicTable(hedi_models)
summary(hedi_results)
capture.output(hedi_results,file="mhi_hedi.txt")

write.table((hedi_results[["table"]]),file = "mhi_hedi_AICTable.csv",sep = ",")

hedi.psi.ma<-modAvg(aic.tab=hedi_results,param="psi",index = 1:nrow(hedi_results$table),conf = 0.95,predict = F,global_mhi)
hedi.p.ma<-modAvg(aic.tab=hedi_results,param="p",index = 1:nrow(hedi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(hedi.psi.ma,file="mhi_hedi_psi.csv",sep=",")
write.table(hedi.p.ma,file="mhi_hedi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/HEPO")
getwd()

hepo_count<-read.csv("HEPO_count.csv")

hepo_count<-data.frame(hepo_count,row.names = 1)

hepo<-createPao(data=hepo_count,unitcov=hab,survcov=obs)

is.pao(hepo)

names(hepo)
class(hepo)

hepo$unitcov
hepo$survcov

mod1_hepo<-occMod(model=list(psi~1,p~1),data=hepo,type="so")
mod2_hepo<-occMod(model=list(psi~Lat,p~1),data=hepo,type="so")
mod3_hepo<-occMod(model=list(psi~Long,p~1),data=hepo,type="so")
mod4_hepo<-occMod(model=list(psi~Lat+Long,p~1),data=hepo,type="so")
mod5_hepo<-occMod(model=list(psi~Hab,p~1),data=hepo,type="so")
mod6_hepo<-occMod(model=list(psi~Hab+Depth,p~1),data=hepo,type="so")
mod7_hepo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=hepo,type="so")
mod8_hepo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=hepo,type="so")
mod9_hepo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=hepo,type="so")
mod10_hepo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=hepo,type="so")
mod11_hepo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=hepo,type="so")
mod12_hepo<-occMod(model=list(psi~1,p~Effort),data=hepo,type="so")
mod13_hepo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=hepo,type="so")
mod14_hepo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=hepo,type="so")
mod15_hepo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=hepo,type="so")
mod16_hepo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=hepo,type="so")
mod17_hepo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=hepo,type="so")
mod18_hepo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=hepo,type="so")
mod19_hepo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=hepo,type="so")
mod20_hepo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=hepo,type="so")

hepo_models<-list(mod1_hepo,mod2_hepo,mod3_hepo,mod4_hepo,mod5_hepo,mod6_hepo,mod7_hepo,mod8_hepo,mod9_hepo,mod10_hepo,mod11_hepo,mod12_hepo,mod13_hepo,mod14_hepo,mod15_hepo,mod16_hepo,mod17_hepo,mod18_hepo,mod19_hepo,mod20_hepo)
hepo_results<-createAicTable(hepo_models)
summary(hepo_results)
capture.output(hepo_results,file="mhi_hepo.txt")

write.table((hepo_results[["table"]]),file = "mhi_hepo_AICTable.csv",sep = ",")

hepo.psi.ma<-modAvg(aic.tab=hepo_results,param="psi",index = 1:nrow(hepo_results$table),conf = 0.95,predict = F,global_mhi)
hepo.p.ma<-modAvg(aic.tab=hepo_results,param="p",index = 1:nrow(hepo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(hepo.psi.ma,file="mhi_hepo_psi.csv",sep=",")
write.table(hepo.p.ma,file="mhi_hepo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/HETH")
getwd()

heth_count<-read.csv("HETH_count.csv")

heth_count<-data.frame(heth_count,row.names = 1)

heth<-createPao(data=heth_count,unitcov=hab,survcov=obs)

is.pao(heth)

names(heth)
class(heth)

heth$unitcov
heth$survcov

mod1_heth<-occMod(model=list(psi~1,p~1),data=heth,type="so")
mod2_heth<-occMod(model=list(psi~Lat,p~1),data=heth,type="so")
mod3_heth<-occMod(model=list(psi~Long,p~1),data=heth,type="so")
mod4_heth<-occMod(model=list(psi~Lat+Long,p~1),data=heth,type="so")
mod5_heth<-occMod(model=list(psi~Hab,p~1),data=heth,type="so")
mod6_heth<-occMod(model=list(psi~Hab+Depth,p~1),data=heth,type="so")
mod7_heth<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=heth,type="so")
mod8_heth<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=heth,type="so")
mod9_heth<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=heth,type="so")
mod10_heth<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=heth,type="so")
mod11_heth<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=heth,type="so")
mod12_heth<-occMod(model=list(psi~1,p~Effort),data=heth,type="so")
mod13_heth<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=heth,type="so")
mod14_heth<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=heth,type="so")
mod15_heth<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=heth,type="so")
mod16_heth<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=heth,type="so")
mod17_heth<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=heth,type="so")
mod18_heth<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=heth,type="so")
mod19_heth<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=heth,type="so")
mod20_heth<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=heth,type="so")

heth_models<-list(mod1_heth,mod2_heth,mod3_heth,mod4_heth,mod5_heth,mod6_heth,mod7_heth,mod8_heth,mod9_heth,mod10_heth,mod11_heth,mod12_heth,mod13_heth,mod14_heth,mod15_heth,mod16_heth,mod17_heth,mod18_heth,mod19_heth,mod20_heth)
heth_results<-createAicTable(heth_models)
summary(heth_results)
capture.output(heth_results,file="mhi_heth.txt")

write.table((heth_results[["table"]]),file = "mhi_heth_AICTable.csv",sep = ",")

heth.psi.ma<-modAvg(aic.tab=heth_results,param="psi",index = 1:nrow(heth_results$table),conf = 0.95,predict = F,global_mhi)
heth.p.ma<-modAvg(aic.tab=heth_results,param="p",index = 1:nrow(heth_results$table),conf = 0.95,predict = F,global_mhi)

write.table(heth.psi.ma,file="mhi_heth_psi.csv",sep=",")
write.table(heth.p.ma,file="mhi_heth_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/INAN")
getwd()

inan_count<-read.csv("INAN_count.csv")

inan_count<-data.frame(inan_count,row.names = 1)

inan<-createPao(data=inan_count,unitcov=hab,survcov=obs)

is.pao(inan)

names(inan)
class(inan)

inan$unitcov
inan$survcov

mod1_inan<-occMod(model=list(psi~1,p~1),data=inan,type="so")
mod2_inan<-occMod(model=list(psi~Lat,p~1),data=inan,type="so")
mod3_inan<-occMod(model=list(psi~Long,p~1),data=inan,type="so")
mod4_inan<-occMod(model=list(psi~Lat+Long,p~1),data=inan,type="so")
mod5_inan<-occMod(model=list(psi~Hab,p~1),data=inan,type="so")
mod6_inan<-occMod(model=list(psi~Hab+Depth,p~1),data=inan,type="so")
mod7_inan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=inan,type="so")
mod8_inan<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=inan,type="so")
mod9_inan<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=inan,type="so")
mod10_inan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=inan,type="so")
mod11_inan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=inan,type="so")
mod12_inan<-occMod(model=list(psi~1,p~Effort),data=inan,type="so")
mod13_inan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=inan,type="so")
mod14_inan<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=inan,type="so")
mod15_inan<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=inan,type="so")
mod16_inan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=inan,type="so")
mod17_inan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=inan,type="so")
mod18_inan<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=inan,type="so")
mod19_inan<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=inan,type="so")
mod20_inan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=inan,type="so")

inan_models<-list(mod1_inan,mod2_inan,mod3_inan,mod4_inan,mod5_inan,mod6_inan,mod7_inan,mod8_inan,mod9_inan,mod10_inan,mod11_inan,mod12_inan,mod13_inan,mod14_inan,mod15_inan,mod16_inan,mod17_inan,mod18_inan,mod19_inan,mod20_inan)
inan_results<-createAicTable(inan_models)
summary(inan_results)
capture.output(inan_results,file="mhi_inan.txt")

write.table((inan_results[["table"]]),file = "mhi_inan_AICTable.csv",sep = ",")

inan.psi.ma<-modAvg(aic.tab=inan_results,param="psi",index = 1:nrow(inan_results$table),conf = 0.95,predict = F,global_mhi)
inan.p.ma<-modAvg(aic.tab=inan_results,param="p",index = 1:nrow(inan_results$table),conf = 0.95,predict = F,global_mhi)

write.table(inan.psi.ma,file="mhi_inan_psi.csv",sep=",")
write.table(inan.p.ma,file="mhi_inan_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/INPA")
getwd()

inpa_count<-read.csv("INPA_count.csv")

inpa_count<-data.frame(inpa_count,row.names = 1)

inpa<-createPao(data=inpa_count,unitcov=hab,survcov=obs)

is.pao(inpa)

names(inpa)
class(inpa)

inpa$unitcov
inpa$survcov

mod1_inpa<-occMod(model=list(psi~1,p~1),data=inpa,type="so")
mod2_inpa<-occMod(model=list(psi~Lat,p~1),data=inpa,type="so")
mod3_inpa<-occMod(model=list(psi~Long,p~1),data=inpa,type="so")
mod4_inpa<-occMod(model=list(psi~Lat+Long,p~1),data=inpa,type="so")
mod5_inpa<-occMod(model=list(psi~Hab,p~1),data=inpa,type="so")
mod6_inpa<-occMod(model=list(psi~Hab+Depth,p~1),data=inpa,type="so")
mod7_inpa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=inpa,type="so")
mod8_inpa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=inpa,type="so")
mod9_inpa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=inpa,type="so")
mod10_inpa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=inpa,type="so")
mod11_inpa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=inpa,type="so")
mod12_inpa<-occMod(model=list(psi~1,p~Effort),data=inpa,type="so")
mod13_inpa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=inpa,type="so")
mod14_inpa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=inpa,type="so")
mod15_inpa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=inpa,type="so")
mod16_inpa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=inpa,type="so")
mod17_inpa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=inpa,type="so")
mod18_inpa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=inpa,type="so")
mod19_inpa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=inpa,type="so")
mod20_inpa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=inpa,type="so")

inpa_models<-list(mod1_inpa,mod2_inpa,mod3_inpa,mod4_inpa,mod5_inpa,mod6_inpa,mod7_inpa,mod8_inpa,mod9_inpa,mod10_inpa,mod11_inpa,mod12_inpa,mod13_inpa,mod14_inpa,mod15_inpa,mod16_inpa,mod17_inpa,mod18_inpa,mod19_inpa,mod20_inpa)
inpa_results<-createAicTable(inpa_models)
summary(inpa_results)
capture.output(inpa_results,file="mhi_inpa.txt")

write.table((inpa_results[["table"]]),file = "mhi_inpa_AICTable.csv",sep = ",")

inpa.psi.ma<-modAvg(aic.tab=inpa_results,param="psi",index = 1:nrow(inpa_results$table),conf = 0.95,predict = F,global_mhi)
inpa.p.ma<-modAvg(aic.tab=inpa_results,param="p",index = 1:nrow(inpa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(inpa.psi.ma,file="mhi_inpa_psi.csv",sep=",")
write.table(inpa.p.ma,file="mhi_inpa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/INUM")
getwd()

inum_count<-read.csv("INUM_count.csv")

inum_count<-data.frame(inum_count,row.names = 1)

inum<-createPao(data=inum_count,unitcov=hab,survcov=obs)

is.pao(inum)

names(inum)
class(inum)

inum$unitcov
inum$survcov

mod1_inum<-occMod(model=list(psi~1,p~1),data=inum,type="so")
mod2_inum<-occMod(model=list(psi~Lat,p~1),data=inum,type="so")
mod3_inum<-occMod(model=list(psi~Long,p~1),data=inum,type="so")
mod4_inum<-occMod(model=list(psi~Lat+Long,p~1),data=inum,type="so")
mod5_inum<-occMod(model=list(psi~Hab,p~1),data=inum,type="so")
mod6_inum<-occMod(model=list(psi~Hab+Depth,p~1),data=inum,type="so")
mod7_inum<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=inum,type="so")
mod8_inum<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=inum,type="so")
mod9_inum<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=inum,type="so")
mod10_inum<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=inum,type="so")
mod11_inum<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=inum,type="so")
mod12_inum<-occMod(model=list(psi~1,p~Effort),data=inum,type="so")
mod13_inum<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=inum,type="so")
mod14_inum<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=inum,type="so")
mod15_inum<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=inum,type="so")
mod16_inum<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=inum,type="so")
mod17_inum<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=inum,type="so")
mod18_inum<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=inum,type="so")
mod19_inum<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=inum,type="so")
mod20_inum<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=inum,type="so")

inum_models<-list(mod1_inum,mod2_inum,mod3_inum,mod4_inum,mod5_inum,mod6_inum,mod7_inum,mod8_inum,mod9_inum,mod10_inum,mod11_inum,mod12_inum,mod13_inum,mod14_inum,mod15_inum,mod16_inum,mod17_inum,mod18_inum,mod19_inum,mod20_inum)
inum_results<-createAicTable(inum_models)
summary(inum_results)
capture.output(inum_results,file="mhi_inum.txt")

write.table((inum_results[["table"]]),file = "mhi_inum_AICTable.csv",sep = ",")

inum.psi.ma<-modAvg(aic.tab=inum_results,param="psi",index = 1:nrow(inum_results$table),conf = 0.95,predict = F,global_mhi)
inum.p.ma<-modAvg(aic.tab=inum_results,param="p",index = 1:nrow(inum_results$table),conf = 0.95,predict = F,global_mhi)

write.table(inum.psi.ma,file="mhi_inum_psi.csv",sep=",")
write.table(inum.p.ma,file="mhi_inum_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/KUSA")
getwd()

kusa_count<-read.csv("KUSA_count.csv")

kusa_count<-data.frame(kusa_count,row.names = 1)

kusa<-createPao(data=kusa_count,unitcov=hab,survcov=obs)

is.pao(kusa)

names(kusa)
class(kusa)

kusa$unitcov
kusa$survcov

mod1_kusa<-occMod(model=list(psi~1,p~1),data=kusa,type="so")
mod2_kusa<-occMod(model=list(psi~Lat,p~1),data=kusa,type="so")
mod3_kusa<-occMod(model=list(psi~Long,p~1),data=kusa,type="so")
mod4_kusa<-occMod(model=list(psi~Lat+Long,p~1),data=kusa,type="so")
mod5_kusa<-occMod(model=list(psi~Hab,p~1),data=kusa,type="so")
mod6_kusa<-occMod(model=list(psi~Hab+Depth,p~1),data=kusa,type="so")
mod7_kusa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=kusa,type="so")
mod8_kusa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=kusa,type="so")
mod9_kusa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=kusa,type="so")
mod10_kusa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=kusa,type="so")
mod11_kusa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=kusa,type="so")
mod12_kusa<-occMod(model=list(psi~1,p~Effort),data=kusa,type="so")
mod13_kusa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=kusa,type="so")
mod14_kusa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=kusa,type="so")
mod15_kusa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=kusa,type="so")
mod16_kusa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=kusa,type="so")
mod17_kusa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=kusa,type="so")
mod18_kusa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=kusa,type="so")
mod19_kusa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=kusa,type="so")
mod20_kusa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=kusa,type="so")

kusa_models<-list(mod1_kusa,mod2_kusa,mod3_kusa,mod4_kusa,mod5_kusa,mod6_kusa,mod7_kusa,mod8_kusa,mod9_kusa,mod10_kusa,mod11_kusa,mod12_kusa,mod13_kusa,mod14_kusa,mod15_kusa,mod16_kusa,mod17_kusa,mod18_kusa,mod19_kusa,mod20_kusa)
kusa_results<-createAicTable(kusa_models)
summary(kusa_results)
capture.output(kusa_results,file="mhi_kusa.txt")

write.table((kusa_results[["table"]]),file = "mhi_kusa_AICTable.csv",sep = ",")

kusa.psi.ma<-modAvg(aic.tab=kusa_results,param="psi",index = 1:nrow(kusa_results$table),conf = 0.95,predict = F,global_mhi)
kusa.p.ma<-modAvg(aic.tab=kusa_results,param="p",index = 1:nrow(kusa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(kusa.psi.ma,file="mhi_kusa_psi.csv",sep=",")
write.table(kusa.p.ma,file="mhi_kusa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/KYCI")
getwd()

kyci_count<-read.csv("KYCI_count.csv")

kyci_count<-data.frame(kyci_count,row.names = 1)

kyci<-createPao(data=kyci_count,unitcov=hab,survcov=obs)

is.pao(kyci)

names(kyci)
class(kyci)

kyci$unitcov
kyci$survcov

mod1_kyci<-occMod(model=list(psi~1,p~1),data=kyci,type="so")
mod2_kyci<-occMod(model=list(psi~Lat,p~1),data=kyci,type="so")
mod3_kyci<-occMod(model=list(psi~Long,p~1),data=kyci,type="so")
mod4_kyci<-occMod(model=list(psi~Lat+Long,p~1),data=kyci,type="so")
mod5_kyci<-occMod(model=list(psi~Hab,p~1),data=kyci,type="so")
mod6_kyci<-occMod(model=list(psi~Hab+Depth,p~1),data=kyci,type="so")
mod7_kyci<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=kyci,type="so")
mod8_kyci<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=kyci,type="so")
mod9_kyci<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=kyci,type="so")
mod10_kyci<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=kyci,type="so")
mod11_kyci<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=kyci,type="so")
mod12_kyci<-occMod(model=list(psi~1,p~Effort),data=kyci,type="so")
mod13_kyci<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=kyci,type="so")
mod14_kyci<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=kyci,type="so")
mod15_kyci<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=kyci,type="so")
mod16_kyci<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=kyci,type="so")
mod17_kyci<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=kyci,type="so")
mod18_kyci<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=kyci,type="so")
mod19_kyci<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=kyci,type="so")
mod20_kyci<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=kyci,type="so")

kyci_models<-list(mod1_kyci,mod2_kyci,mod3_kyci,mod4_kyci,mod5_kyci,mod6_kyci,mod7_kyci,mod8_kyci,mod9_kyci,mod10_kyci,mod11_kyci,mod12_kyci,mod13_kyci,mod14_kyci,mod15_kyci,mod16_kyci,mod17_kyci,mod18_kyci,mod19_kyci,mod20_kyci)
kyci_results<-createAicTable(kyci_models)
summary(kyci_results)
capture.output(kyci_results,file="mhi_kyci.txt")

write.table((kyci_results[["table"]]),file = "mhi_kyci_AICTable.csv",sep = ",")

kyci.psi.ma<-modAvg(aic.tab=kyci_results,param="psi",index = 1:nrow(kyci_results$table),conf = 0.95,predict = F,global_mhi)
kyci.p.ma<-modAvg(aic.tab=kyci_results,param="p",index = 1:nrow(kyci_results$table),conf = 0.95,predict = F,global_mhi)

write.table(kyci.psi.ma,file="mhi_kyci_psi.csv",sep=",")
write.table(kyci.p.ma,file="mhi_kyci_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/KYSA")
getwd()

kysa_count<-read.csv("KYSA_count.csv")

kysa_count<-data.frame(kysa_count,row.names = 1)

kysa<-createPao(data=kysa_count,unitcov=hab,survcov=obs)

is.pao(kysa)

names(kysa)
class(kysa)

kysa$unitcov
kysa$survcov

mod1_kysa<-occMod(model=list(psi~1,p~1),data=kysa,type="so")
mod2_kysa<-occMod(model=list(psi~Lat,p~1),data=kysa,type="so")
mod3_kysa<-occMod(model=list(psi~Long,p~1),data=kysa,type="so")
mod4_kysa<-occMod(model=list(psi~Lat+Long,p~1),data=kysa,type="so")
mod5_kysa<-occMod(model=list(psi~Hab,p~1),data=kysa,type="so")
mod6_kysa<-occMod(model=list(psi~Hab+Depth,p~1),data=kysa,type="so")
mod7_kysa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=kysa,type="so")
mod8_kysa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=kysa,type="so")
mod9_kysa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=kysa,type="so")
mod10_kysa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=kysa,type="so")
mod11_kysa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=kysa,type="so")
mod12_kysa<-occMod(model=list(psi~1,p~Effort),data=kysa,type="so")
mod13_kysa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=kysa,type="so")
mod14_kysa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=kysa,type="so")
mod15_kysa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=kysa,type="so")
mod16_kysa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=kysa,type="so")
mod17_kysa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=kysa,type="so")
mod18_kysa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=kysa,type="so")
mod19_kysa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=kysa,type="so")
mod20_kysa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=kysa,type="so")

kysa_models<-list(mod1_kysa,mod2_kysa,mod3_kysa,mod4_kysa,mod5_kysa,mod6_kysa,mod7_kysa,mod8_kysa,mod9_kysa,mod10_kysa,mod11_kysa,mod12_kysa,mod13_kysa,mod14_kysa,mod15_kysa,mod16_kysa,mod17_kysa,mod18_kysa,mod19_kysa,mod20_kysa)
kysa_results<-createAicTable(kysa_models)
summary(kysa_results)
capture.output(kysa_results,file="mhi_kysa.txt")

write.table((kysa_results[["table"]]),file = "mhi_kysa_AICTable.csv",sep = ",")

kysa.psi.ma<-modAvg(aic.tab=kysa_results,param="psi",index = 1:nrow(kysa_results$table),conf = 0.95,predict = F,global_mhi)
kysa.p.ma<-modAvg(aic.tab=kysa_results,param="p",index = 1:nrow(kysa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(kysa.psi.ma,file="mhi_kysa_psi.csv",sep=",")
write.table(kysa.p.ma,file="mhi_kysa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/KYVA")
getwd()

kyva_count<-read.csv("KYVA_count.csv")

kyva_count<-data.frame(kyva_count,row.names = 1)

kyva<-createPao(data=kyva_count,unitcov=hab,survcov=obs)

is.pao(kyva)

names(kyva)
class(kyva)

kyva$unitcov
kyva$survcov

mod1_kyva<-occMod(model=list(psi~1,p~1),data=kyva,type="so")
mod2_kyva<-occMod(model=list(psi~Lat,p~1),data=kyva,type="so")
mod3_kyva<-occMod(model=list(psi~Long,p~1),data=kyva,type="so")
mod4_kyva<-occMod(model=list(psi~Lat+Long,p~1),data=kyva,type="so")
mod5_kyva<-occMod(model=list(psi~Hab,p~1),data=kyva,type="so")
mod6_kyva<-occMod(model=list(psi~Hab+Depth,p~1),data=kyva,type="so")
mod7_kyva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=kyva,type="so")
mod8_kyva<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=kyva,type="so")
mod9_kyva<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=kyva,type="so")
mod10_kyva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=kyva,type="so")
mod11_kyva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=kyva,type="so")
mod12_kyva<-occMod(model=list(psi~1,p~Effort),data=kyva,type="so")
mod13_kyva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=kyva,type="so")
mod14_kyva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=kyva,type="so")
mod15_kyva<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=kyva,type="so")
mod16_kyva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=kyva,type="so")
mod17_kyva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=kyva,type="so")
mod18_kyva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=kyva,type="so")
mod19_kyva<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=kyva,type="so")
mod20_kyva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=kyva,type="so")

kyva_models<-list(mod1_kyva,mod2_kyva,mod3_kyva,mod4_kyva,mod5_kyva,mod6_kyva,mod7_kyva,mod8_kyva,mod9_kyva,mod10_kyva,mod11_kyva,mod12_kyva,mod13_kyva,mod14_kyva,mod15_kyva,mod16_kyva,mod17_kyva,mod18_kyva,mod19_kyva,mod20_kyva)
kyva_results<-createAicTable(kyva_models)
summary(kyva_results)
capture.output(kyva_results,file="mhi_kyva.txt")

write.table((kyva_results[["table"]]),file = "mhi_kyva_AICTable.csv",sep = ",")

kyva.psi.ma<-modAvg(aic.tab=kyva_results,param="psi",index = 1:nrow(kyva_results$table),conf = 0.95,predict = F,global_mhi)
kyva.p.ma<-modAvg(aic.tab=kyva_results,param="p",index = 1:nrow(kyva_results$table),conf = 0.95,predict = F,global_mhi)

write.table(kyva.psi.ma,file="mhi_kyva_psi.csv",sep=",")
write.table(kyva.p.ma,file="mhi_kyva_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/LAFO")
getwd()

lafo_count<-read.csv("LAFO_count.csv")

lafo_count<-data.frame(lafo_count,row.names = 1)

lafo<-createPao(data=lafo_count,unitcov=hab,survcov=obs)

is.pao(lafo)

names(lafo)
class(lafo)

lafo$unitcov
lafo$survcov

mod1_lafo<-occMod(model=list(psi~1,p~1),data=lafo,type="so")
mod2_lafo<-occMod(model=list(psi~Lat,p~1),data=lafo,type="so")
mod3_lafo<-occMod(model=list(psi~Long,p~1),data=lafo,type="so")
mod4_lafo<-occMod(model=list(psi~Lat+Long,p~1),data=lafo,type="so")
mod5_lafo<-occMod(model=list(psi~Hab,p~1),data=lafo,type="so")
mod6_lafo<-occMod(model=list(psi~Hab+Depth,p~1),data=lafo,type="so")
mod7_lafo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=lafo,type="so")
mod8_lafo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=lafo,type="so")
mod9_lafo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=lafo,type="so")
mod10_lafo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=lafo,type="so")
mod11_lafo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=lafo,type="so")
mod12_lafo<-occMod(model=list(psi~1,p~Effort),data=lafo,type="so")
mod13_lafo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=lafo,type="so")
mod14_lafo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=lafo,type="so")
mod15_lafo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=lafo,type="so")
mod16_lafo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=lafo,type="so")
mod17_lafo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=lafo,type="so")
mod18_lafo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=lafo,type="so")
mod19_lafo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=lafo,type="so")
mod20_lafo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=lafo,type="so")

lafo_models<-list(mod1_lafo,mod2_lafo,mod3_lafo,mod4_lafo,mod5_lafo,mod6_lafo,mod7_lafo,mod8_lafo,mod9_lafo,mod10_lafo,mod11_lafo,mod12_lafo,mod13_lafo,mod14_lafo,mod15_lafo,mod16_lafo,mod17_lafo,mod18_lafo,mod19_lafo,mod20_lafo)
lafo_results<-createAicTable(lafo_models)
summary(lafo_results)
capture.output(lafo_results,file="mhi_lafo.txt")

write.table((lafo_results[["table"]]),file = "mhi_lafo_AICTable.csv",sep = ",")

lafo.psi.ma<-modAvg(aic.tab=lafo_results,param="psi",index = 1:nrow(lafo_results$table),conf = 0.95,predict = F,global_mhi)
lafo.p.ma<-modAvg(aic.tab=lafo_results,param="p",index = 1:nrow(lafo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(lafo.psi.ma,file="mhi_lafo_psi.csv",sep=",")
write.table(lafo.p.ma,file="mhi_lafo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/LAPH")
getwd()

laph_count<-read.csv("LAPH_count.csv")

laph_count<-data.frame(laph_count,row.names = 1)

laph<-createPao(data=laph_count,unitcov=hab,survcov=obs)

is.pao(laph)

names(laph)
class(laph)

laph$unitcov
laph$survcov

mod1_laph<-occMod(model=list(psi~1,p~1),data=laph,type="so")
mod2_laph<-occMod(model=list(psi~Lat,p~1),data=laph,type="so")
mod3_laph<-occMod(model=list(psi~Long,p~1),data=laph,type="so")
mod4_laph<-occMod(model=list(psi~Lat+Long,p~1),data=laph,type="so")
mod5_laph<-occMod(model=list(psi~Hab,p~1),data=laph,type="so")
mod6_laph<-occMod(model=list(psi~Hab+Depth,p~1),data=laph,type="so")
mod7_laph<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=laph,type="so")
mod8_laph<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=laph,type="so")
mod9_laph<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=laph,type="so")
mod10_laph<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=laph,type="so")
mod11_laph<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=laph,type="so")
mod12_laph<-occMod(model=list(psi~1,p~Effort),data=laph,type="so")
mod13_laph<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=laph,type="so")
mod14_laph<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=laph,type="so")
mod15_laph<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=laph,type="so")
mod16_laph<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=laph,type="so")
mod17_laph<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=laph,type="so")
mod18_laph<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=laph,type="so")
mod19_laph<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=laph,type="so")
mod20_laph<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=laph,type="so")

laph_models<-list(mod1_laph,mod2_laph,mod3_laph,mod4_laph,mod5_laph,mod6_laph,mod7_laph,mod8_laph,mod9_laph,mod10_laph,mod11_laph,mod12_laph,mod13_laph,mod14_laph,mod15_laph,mod16_laph,mod17_laph,mod18_laph,mod19_laph,mod20_laph)
laph_results<-createAicTable(laph_models)
summary(laph_results)
capture.output(laph_results,file="mhi_laph.txt")

write.table((laph_results[["table"]]),file = "mhi_laph_AICTable.csv",sep = ",")

laph.psi.ma<-modAvg(aic.tab=laph_results,param="psi",index = 1:nrow(laph_results$table),conf = 0.95,predict = F,global_mhi)
laph.p.ma<-modAvg(aic.tab=laph_results,param="p",index = 1:nrow(laph_results$table),conf = 0.95,predict = F,global_mhi)

write.table(laph.psi.ma,file="mhi_laph_psi.csv",sep=",")
write.table(laph.p.ma,file="mhi_laph_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/LIZA")
getwd()

liza_count<-read.csv("LIZA_count.csv")

liza_count<-data.frame(liza_count,row.names = 1)

liza<-createPao(data=liza_count,unitcov=hab,survcov=obs)

is.pao(liza)

names(liza)
class(liza)

liza$unitcov
liza$survcov

mod1_liza<-occMod(model=list(psi~1,p~1),data=liza,type="so")
mod2_liza<-occMod(model=list(psi~Lat,p~1),data=liza,type="so")
mod3_liza<-occMod(model=list(psi~Long,p~1),data=liza,type="so")
mod4_liza<-occMod(model=list(psi~Lat+Long,p~1),data=liza,type="so")
mod5_liza<-occMod(model=list(psi~Hab,p~1),data=liza,type="so")
mod6_liza<-occMod(model=list(psi~Hab+Depth,p~1),data=liza,type="so")
mod7_liza<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=liza,type="so")
mod8_liza<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=liza,type="so")
mod9_liza<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=liza,type="so")
mod10_liza<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=liza,type="so")
mod11_liza<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=liza,type="so")
mod12_liza<-occMod(model=list(psi~1,p~Effort),data=liza,type="so")
mod13_liza<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=liza,type="so")
mod14_liza<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=liza,type="so")
mod15_liza<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=liza,type="so")
mod16_liza<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=liza,type="so")
mod17_liza<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=liza,type="so")
mod18_liza<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=liza,type="so")
mod19_liza<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=liza,type="so")
mod20_liza<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=liza,type="so")

liza_models<-list(mod1_liza,mod2_liza,mod3_liza,mod4_liza,mod5_liza,mod6_liza,mod7_liza,mod8_liza,mod9_liza,mod10_liza,mod11_liza,mod12_liza,mod13_liza,mod14_liza,mod15_liza,mod16_liza,mod17_liza,mod18_liza,mod19_liza,mod20_liza)
liza_results<-createAicTable(liza_models)
summary(liza_results)
capture.output(liza_results,file="mhi_liza.txt")

write.table((liza_results[["table"]]),file = "mhi_liza_AICTable.csv",sep = ",")

liza.psi.ma<-modAvg(aic.tab=liza_results,param="psi",index = 1:nrow(liza_results$table),conf = 0.95,predict = F,global_mhi)
liza.p.ma<-modAvg(aic.tab=liza_results,param="p",index = 1:nrow(liza_results$table),conf = 0.95,predict = F,global_mhi)

write.table(liza.psi.ma,file="mhi_liza_psi.csv",sep=",")
write.table(liza.p.ma,file="mhi_liza_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/LUFU")
getwd()

lufu_count<-read.csv("LUFU_count.csv")

lufu_count<-data.frame(lufu_count,row.names = 1)

lufu<-createPao(data=lufu_count,unitcov=hab,survcov=obs)

is.pao(lufu)

names(lufu)
class(lufu)

lufu$unitcov
lufu$survcov

mod1_lufu<-occMod(model=list(psi~1,p~1),data=lufu,type="so")
mod2_lufu<-occMod(model=list(psi~Lat,p~1),data=lufu,type="so")
mod3_lufu<-occMod(model=list(psi~Long,p~1),data=lufu,type="so")
mod4_lufu<-occMod(model=list(psi~Lat+Long,p~1),data=lufu,type="so")
mod5_lufu<-occMod(model=list(psi~Hab,p~1),data=lufu,type="so")
mod6_lufu<-occMod(model=list(psi~Hab+Depth,p~1),data=lufu,type="so")
mod7_lufu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=lufu,type="so")
mod8_lufu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=lufu,type="so")
mod9_lufu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=lufu,type="so")
mod10_lufu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=lufu,type="so")
mod11_lufu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=lufu,type="so")
mod12_lufu<-occMod(model=list(psi~1,p~Effort),data=lufu,type="so")
mod13_lufu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=lufu,type="so")
mod14_lufu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=lufu,type="so")
mod15_lufu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=lufu,type="so")
mod16_lufu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=lufu,type="so")
mod17_lufu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=lufu,type="so")
mod18_lufu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=lufu,type="so")
mod19_lufu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=lufu,type="so")
mod20_lufu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=lufu,type="so")

lufu_models<-list(mod1_lufu,mod2_lufu,mod3_lufu,mod4_lufu,mod5_lufu,mod6_lufu,mod7_lufu,mod8_lufu,mod9_lufu,mod10_lufu,mod11_lufu,mod12_lufu,mod13_lufu,mod14_lufu,mod15_lufu,mod16_lufu,mod17_lufu,mod18_lufu,mod19_lufu,mod20_lufu)
lufu_results<-createAicTable(lufu_models)
summary(lufu_results)
capture.output(lufu_results,file="mhi_lufu.txt")

write.table((lufu_results[["table"]]),file = "mhi_lufu_AICTable.csv",sep = ",")

lufu.psi.ma<-modAvg(aic.tab=lufu_results,param="psi",index = 1:nrow(lufu_results$table),conf = 0.95,predict = F,global_mhi)
lufu.p.ma<-modAvg(aic.tab=lufu_results,param="p",index = 1:nrow(lufu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(lufu.psi.ma,file="mhi_lufu_psi.csv",sep=",")
write.table(lufu.p.ma,file="mhi_lufu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/LUKA")
getwd()

luka_count<-read.csv("LUKA_count.csv")

luka_count<-data.frame(luka_count,row.names = 1)

luka<-createPao(data=luka_count,unitcov=hab,survcov=obs)

is.pao(luka)

names(luka)
class(luka)

luka$unitcov
luka$survcov

mod1_luka<-occMod(model=list(psi~1,p~1),data=luka,type="so")
mod2_luka<-occMod(model=list(psi~Lat,p~1),data=luka,type="so")
mod3_luka<-occMod(model=list(psi~Long,p~1),data=luka,type="so")
mod4_luka<-occMod(model=list(psi~Lat+Long,p~1),data=luka,type="so")
mod5_luka<-occMod(model=list(psi~Hab,p~1),data=luka,type="so")
mod6_luka<-occMod(model=list(psi~Hab+Depth,p~1),data=luka,type="so")
mod7_luka<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=luka,type="so")
mod8_luka<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=luka,type="so")
mod9_luka<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=luka,type="so")
mod10_luka<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=luka,type="so")
mod11_luka<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=luka,type="so")
mod12_luka<-occMod(model=list(psi~1,p~Effort),data=luka,type="so")
mod13_luka<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=luka,type="so")
mod14_luka<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=luka,type="so")
mod15_luka<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=luka,type="so")
mod16_luka<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=luka,type="so")
mod17_luka<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=luka,type="so")
mod18_luka<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=luka,type="so")
mod19_luka<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=luka,type="so")
mod20_luka<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=luka,type="so")

luka_models<-list(mod1_luka,mod2_luka,mod3_luka,mod4_luka,mod5_luka,mod6_luka,mod7_luka,mod8_luka,mod9_luka,mod10_luka,mod11_luka,mod12_luka,mod13_luka,mod14_luka,mod15_luka,mod16_luka,mod17_luka,mod18_luka,mod19_luka,mod20_luka)
luka_results<-createAicTable(luka_models)
summary(luka_results)
capture.output(luka_results,file="mhi_luka.txt")

write.table((luka_results[["table"]]),file = "mhi_luka_AICTable.csv",sep = ",")

luka.psi.ma<-modAvg(aic.tab=luka_results,param="psi",index = 1:nrow(luka_results$table),conf = 0.95,predict = F,global_mhi)
luka.p.ma<-modAvg(aic.tab=luka_results,param="p",index = 1:nrow(luka_results$table),conf = 0.95,predict = F,global_mhi)

write.table(luka.psi.ma,file="mhi_luka_psi.csv",sep=",")
write.table(luka.p.ma,file="mhi_luka_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MABI")
getwd()

mabi_count<-read.csv("MABI_count.csv")

mabi_count<-data.frame(mabi_count,row.names = 1)

mabi<-createPao(data=mabi_count,unitcov=hab,survcov=obs)

is.pao(mabi)

names(mabi)
class(mabi)

mabi$unitcov
mabi$survcov

mod1_mabi<-occMod(model=list(psi~1,p~1),data=mabi,type="so")
mod2_mabi<-occMod(model=list(psi~Lat,p~1),data=mabi,type="so")
mod3_mabi<-occMod(model=list(psi~Long,p~1),data=mabi,type="so")
mod4_mabi<-occMod(model=list(psi~Lat+Long,p~1),data=mabi,type="so")
mod5_mabi<-occMod(model=list(psi~Hab,p~1),data=mabi,type="so")
mod6_mabi<-occMod(model=list(psi~Hab+Depth,p~1),data=mabi,type="so")
mod7_mabi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mabi,type="so")
mod8_mabi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mabi,type="so")
mod9_mabi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mabi,type="so")
mod10_mabi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mabi,type="so")
mod11_mabi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mabi,type="so")
mod12_mabi<-occMod(model=list(psi~1,p~Effort),data=mabi,type="so")
mod13_mabi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mabi,type="so")
mod14_mabi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mabi,type="so")
mod15_mabi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mabi,type="so")
mod16_mabi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mabi,type="so")
mod17_mabi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mabi,type="so")
mod18_mabi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mabi,type="so")
mod19_mabi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mabi,type="so")
mod20_mabi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mabi,type="so")

mabi_models<-list(mod1_mabi,mod2_mabi,mod3_mabi,mod4_mabi,mod5_mabi,mod6_mabi,mod7_mabi,mod8_mabi,mod9_mabi,mod10_mabi,mod11_mabi,mod12_mabi,mod13_mabi,mod14_mabi,mod15_mabi,mod16_mabi,mod17_mabi,mod18_mabi,mod19_mabi,mod20_mabi)
mabi_results<-createAicTable(mabi_models)
summary(mabi_results)
capture.output(mabi_results,file="mhi_mabi.txt")

write.table((mabi_results[["table"]]),file = "mhi_mabi_AICTable.csv",sep = ",")

mabi.psi.ma<-modAvg(aic.tab=mabi_results,param="psi",index = 1:nrow(mabi_results$table),conf = 0.95,predict = F,global_mhi)
mabi.p.ma<-modAvg(aic.tab=mabi_results,param="p",index = 1:nrow(mabi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mabi.psi.ma,file="mhi_mabi_psi.csv",sep=",")
write.table(mabi.p.ma,file="mhi_mabi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MABR")
getwd()

mabr_count<-read.csv("MABR_count.csv")

mabr_count<-data.frame(mabr_count,row.names = 1)

mabr<-createPao(data=mabr_count,unitcov=hab,survcov=obs)

is.pao(mabr)

names(mabr)
class(mabr)

mabr$unitcov
mabr$survcov

mod1_mabr<-occMod(model=list(psi~1,p~1),data=mabr,type="so")
mod2_mabr<-occMod(model=list(psi~Lat,p~1),data=mabr,type="so")
mod3_mabr<-occMod(model=list(psi~Long,p~1),data=mabr,type="so")
mod4_mabr<-occMod(model=list(psi~Lat+Long,p~1),data=mabr,type="so")
mod5_mabr<-occMod(model=list(psi~Hab,p~1),data=mabr,type="so")
mod6_mabr<-occMod(model=list(psi~Hab+Depth,p~1),data=mabr,type="so")
mod7_mabr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mabr,type="so")
mod8_mabr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mabr,type="so")
mod9_mabr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mabr,type="so")
mod10_mabr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mabr,type="so")
mod11_mabr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mabr,type="so")
mod12_mabr<-occMod(model=list(psi~1,p~Effort),data=mabr,type="so")
mod13_mabr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mabr,type="so")
mod14_mabr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mabr,type="so")
mod15_mabr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mabr,type="so")
mod16_mabr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mabr,type="so")
mod17_mabr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mabr,type="so")
mod18_mabr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mabr,type="so")
mod19_mabr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mabr,type="so")
mod20_mabr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mabr,type="so")

mabr_models<-list(mod1_mabr,mod2_mabr,mod3_mabr,mod4_mabr,mod5_mabr,mod6_mabr,mod7_mabr,mod8_mabr,mod9_mabr,mod10_mabr,mod11_mabr,mod12_mabr,mod13_mabr,mod14_mabr,mod15_mabr,mod16_mabr,mod17_mabr,mod18_mabr,mod19_mabr,mod20_mabr)
mabr_results<-createAicTable(mabr_models)
summary(mabr_results)
capture.output(mabr_results,file="mhi_mabr.txt")

write.table((mabr_results[["table"]]),file = "mhi_mabr_AICTable.csv",sep = ",")

mabr.psi.ma<-modAvg(aic.tab=mabr_results,param="psi",index = 1:nrow(mabr_results$table),conf = 0.95,predict = F,global_mhi)
mabr.p.ma<-modAvg(aic.tab=mabr_results,param="p",index = 1:nrow(mabr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mabr.psi.ma,file="mhi_mabr_psi.csv",sep=",")
write.table(mabr.p.ma,file="mhi_mabr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MAGE")
getwd()

mage_count<-read.csv("MAGE_count.csv")

mage_count<-data.frame(mage_count,row.names = 1)

mage<-createPao(data=mage_count,unitcov=hab,survcov=obs)

is.pao(mage)

names(mage)
class(mage)

mage$unitcov
mage$survcov

mod1_mage<-occMod(model=list(psi~1,p~1),data=mage,type="so")
mod2_mage<-occMod(model=list(psi~Lat,p~1),data=mage,type="so")
mod3_mage<-occMod(model=list(psi~Long,p~1),data=mage,type="so")
mod4_mage<-occMod(model=list(psi~Lat+Long,p~1),data=mage,type="so")
mod5_mage<-occMod(model=list(psi~Hab,p~1),data=mage,type="so")
mod6_mage<-occMod(model=list(psi~Hab+Depth,p~1),data=mage,type="so")
mod7_mage<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mage,type="so")
mod8_mage<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mage,type="so")
mod9_mage<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mage,type="so")
mod10_mage<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mage,type="so")
mod11_mage<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mage,type="so")
mod12_mage<-occMod(model=list(psi~1,p~Effort),data=mage,type="so")
mod13_mage<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mage,type="so")
mod14_mage<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mage,type="so")
mod15_mage<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mage,type="so")
mod16_mage<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mage,type="so")
mod17_mage<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mage,type="so")
mod18_mage<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mage,type="so")
mod19_mage<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mage,type="so")
mod20_mage<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mage,type="so")

mage_models<-list(mod1_mage,mod2_mage,mod3_mage,mod4_mage,mod5_mage,mod6_mage,mod7_mage,mod8_mage,mod9_mage,mod10_mage,mod11_mage,mod12_mage,mod13_mage,mod14_mage,mod15_mage,mod16_mage,mod17_mage,mod18_mage,mod19_mage,mod20_mage)
mage_results<-createAicTable(mage_models)
summary(mage_results)
capture.output(mage_results,file="mhi_mage.txt")

write.table((mage_results[["table"]]),file = "mhi_mage_AICTable.csv",sep = ",")

mage.psi.ma<-modAvg(aic.tab=mage_results,param="psi",index = 1:nrow(mage_results$table),conf = 0.95,predict = F,global_mhi)
mage.p.ma<-modAvg(aic.tab=mage_results,param="p",index = 1:nrow(mage_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mage.psi.ma,file="mhi_mage_psi.csv",sep=",")
write.table(mage.p.ma,file="mhi_mage_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MENI")
getwd()

meni_count<-read.csv("MENI_count.csv")

meni_count<-data.frame(meni_count,row.names = 1)

meni<-createPao(data=meni_count,unitcov=hab,survcov=obs)

is.pao(meni)

names(meni)
class(meni)

meni$unitcov
meni$survcov

mod1_meni<-occMod(model=list(psi~1,p~1),data=meni,type="so")
mod2_meni<-occMod(model=list(psi~Lat,p~1),data=meni,type="so")
mod3_meni<-occMod(model=list(psi~Long,p~1),data=meni,type="so")
mod4_meni<-occMod(model=list(psi~Lat+Long,p~1),data=meni,type="so")
mod5_meni<-occMod(model=list(psi~Hab,p~1),data=meni,type="so")
mod6_meni<-occMod(model=list(psi~Hab+Depth,p~1),data=meni,type="so")
mod7_meni<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=meni,type="so")
mod8_meni<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=meni,type="so")
mod9_meni<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=meni,type="so")
mod10_meni<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=meni,type="so")
mod11_meni<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=meni,type="so")
mod12_meni<-occMod(model=list(psi~1,p~Effort),data=meni,type="so")
mod13_meni<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=meni,type="so")
mod14_meni<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=meni,type="so")
mod15_meni<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=meni,type="so")
mod16_meni<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=meni,type="so")
mod17_meni<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=meni,type="so")
mod18_meni<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=meni,type="so")
mod19_meni<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=meni,type="so")
mod20_meni<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=meni,type="so")

meni_models<-list(mod1_meni,mod2_meni,mod3_meni,mod4_meni,mod5_meni,mod6_meni,mod7_meni,mod8_meni,mod9_meni,mod10_meni,mod11_meni,mod12_meni,mod13_meni,mod14_meni,mod15_meni,mod16_meni,mod17_meni,mod18_meni,mod19_meni,mod20_meni)
meni_results<-createAicTable(meni_models)
summary(meni_results)
capture.output(meni_results,file="mhi_meni.txt")

write.table((meni_results[["table"]]),file = "mhi_meni_AICTable.csv",sep = ",")

meni.psi.ma<-modAvg(aic.tab=meni_results,param="psi",index = 1:nrow(meni_results$table),conf = 0.95,predict = F,global_mhi)
meni.p.ma<-modAvg(aic.tab=meni_results,param="p",index = 1:nrow(meni_results$table),conf = 0.95,predict = F,global_mhi)

write.table(meni.psi.ma,file="mhi_meni_psi.csv",sep=",")
write.table(meni.p.ma,file="mhi_meni_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MEVI")
getwd()

mevi_count<-read.csv("MEVI_count.csv")

mevi_count<-data.frame(mevi_count,row.names = 1)

mevi<-createPao(data=mevi_count,unitcov=hab,survcov=obs)

is.pao(mevi)

names(mevi)
class(mevi)

mevi$unitcov
mevi$survcov

mod1_mevi<-occMod(model=list(psi~1,p~1),data=mevi,type="so")
mod2_mevi<-occMod(model=list(psi~Lat,p~1),data=mevi,type="so")
mod3_mevi<-occMod(model=list(psi~Long,p~1),data=mevi,type="so")
mod4_mevi<-occMod(model=list(psi~Lat+Long,p~1),data=mevi,type="so")
mod5_mevi<-occMod(model=list(psi~Hab,p~1),data=mevi,type="so")
mod6_mevi<-occMod(model=list(psi~Hab+Depth,p~1),data=mevi,type="so")
mod7_mevi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mevi,type="so")
mod8_mevi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mevi,type="so")
mod9_mevi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mevi,type="so")
mod10_mevi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mevi,type="so")
mod11_mevi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mevi,type="so")
mod12_mevi<-occMod(model=list(psi~1,p~Effort),data=mevi,type="so")
mod13_mevi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mevi,type="so")
mod14_mevi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mevi,type="so")
mod15_mevi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mevi,type="so")
mod16_mevi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mevi,type="so")
mod17_mevi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mevi,type="so")
mod18_mevi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mevi,type="so")
mod19_mevi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mevi,type="so")
mod20_mevi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mevi,type="so")

mevi_models<-list(mod1_mevi,mod2_mevi,mod3_mevi,mod4_mevi,mod5_mevi,mod6_mevi,mod7_mevi,mod8_mevi,mod9_mevi,mod10_mevi,mod11_mevi,mod12_mevi,mod13_mevi,mod14_mevi,mod15_mevi,mod16_mevi,mod17_mevi,mod18_mevi,mod19_mevi,mod20_mevi)
mevi_results<-createAicTable(mevi_models)
summary(mevi_results)
capture.output(mevi_results,file="mhi_mevi.txt")

write.table((mevi_results[["table"]]),file = "mhi_mevi_AICTable.csv",sep = ",")

mevi.psi.ma<-modAvg(aic.tab=mevi_results,param="psi",index = 1:nrow(mevi_results$table),conf = 0.95,predict = F,global_mhi)
mevi.p.ma<-modAvg(aic.tab=mevi_results,param="p",index = 1:nrow(mevi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mevi.psi.ma,file="mhi_mevi_psi.csv",sep=",")
write.table(mevi.p.ma,file="mhi_mevi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MOGR")
getwd()

mogr_count<-read.csv("MOGR_count.csv")

mogr_count<-data.frame(mogr_count,row.names = 1)

mogr<-createPao(data=mogr_count,unitcov=hab,survcov=obs)

is.pao(mogr)

names(mogr)
class(mogr)

mogr$unitcov
mogr$survcov

mod1_mogr<-occMod(model=list(psi~1,p~1),data=mogr,type="so")
mod2_mogr<-occMod(model=list(psi~Lat,p~1),data=mogr,type="so")
mod3_mogr<-occMod(model=list(psi~Long,p~1),data=mogr,type="so")
mod4_mogr<-occMod(model=list(psi~Lat+Long,p~1),data=mogr,type="so")
mod5_mogr<-occMod(model=list(psi~Hab,p~1),data=mogr,type="so")
mod6_mogr<-occMod(model=list(psi~Hab+Depth,p~1),data=mogr,type="so")
mod7_mogr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mogr,type="so")
mod8_mogr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mogr,type="so")
mod9_mogr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mogr,type="so")
mod10_mogr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mogr,type="so")
mod11_mogr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mogr,type="so")
mod12_mogr<-occMod(model=list(psi~1,p~Effort),data=mogr,type="so")
mod13_mogr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mogr,type="so")
mod14_mogr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mogr,type="so")
mod15_mogr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mogr,type="so")
mod16_mogr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mogr,type="so")
mod17_mogr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mogr,type="so")
mod18_mogr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mogr,type="so")
mod19_mogr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mogr,type="so")
mod20_mogr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mogr,type="so")

mogr_models<-list(mod1_mogr,mod2_mogr,mod3_mogr,mod4_mogr,mod5_mogr,mod6_mogr,mod7_mogr,mod8_mogr,mod9_mogr,mod10_mogr,mod11_mogr,mod12_mogr,mod13_mogr,mod14_mogr,mod15_mogr,mod16_mogr,mod17_mogr,mod18_mogr,mod19_mogr,mod20_mogr)
mogr_results<-createAicTable(mogr_models)
summary(mogr_results)
capture.output(mogr_results,file="mhi_mogr.txt")

write.table((mogr_results[["table"]]),file = "mhi_mogr_AICTable.csv",sep = ",")

mogr.psi.ma<-modAvg(aic.tab=mogr_results,param="psi",index = 1:nrow(mogr_results$table),conf = 0.95,predict = F,global_mhi)
mogr.p.ma<-modAvg(aic.tab=mogr_results,param="p",index = 1:nrow(mogr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mogr.psi.ma,file="mhi_mogr_psi.csv",sep=",")
write.table(mogr.p.ma,file="mhi_mogr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MUFL")
getwd()

mufl_count<-read.csv("MUFL_count.csv")

mufl_count<-data.frame(mufl_count,row.names = 1)

mufl<-createPao(data=mufl_count,unitcov=hab,survcov=obs)

is.pao(mufl)

names(mufl)
class(mufl)

mufl$unitcov
mufl$survcov

mod1_mufl<-occMod(model=list(psi~1,p~1),data=mufl,type="so")
mod2_mufl<-occMod(model=list(psi~Lat,p~1),data=mufl,type="so")
mod3_mufl<-occMod(model=list(psi~Long,p~1),data=mufl,type="so")
mod4_mufl<-occMod(model=list(psi~Lat+Long,p~1),data=mufl,type="so")
mod5_mufl<-occMod(model=list(psi~Hab,p~1),data=mufl,type="so")
mod6_mufl<-occMod(model=list(psi~Hab+Depth,p~1),data=mufl,type="so")
mod7_mufl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mufl,type="so")
mod8_mufl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mufl,type="so")
mod9_mufl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mufl,type="so")
mod10_mufl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mufl,type="so")
mod11_mufl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mufl,type="so")
mod12_mufl<-occMod(model=list(psi~1,p~Effort),data=mufl,type="so")
mod13_mufl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mufl,type="so")
mod14_mufl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mufl,type="so")
mod15_mufl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mufl,type="so")
mod16_mufl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mufl,type="so")
mod17_mufl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mufl,type="so")
mod18_mufl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mufl,type="so")
mod19_mufl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mufl,type="so")
mod20_mufl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mufl,type="so")

mufl_models<-list(mod1_mufl,mod2_mufl,mod3_mufl,mod4_mufl,mod5_mufl,mod6_mufl,mod7_mufl,mod8_mufl,mod9_mufl,mod10_mufl,mod11_mufl,mod12_mufl,mod13_mufl,mod14_mufl,mod15_mufl,mod16_mufl,mod17_mufl,mod18_mufl,mod19_mufl,mod20_mufl)
mufl_results<-createAicTable(mufl_models)
summary(mufl_results)
capture.output(mufl_results,file="mhi_mufl.txt")

write.table((mufl_results[["table"]]),file = "mhi_mufl_AICTable.csv",sep = ",")

mufl.psi.ma<-modAvg(aic.tab=mufl_results,param="psi",index = 1:nrow(mufl_results$table),conf = 0.95,predict = F,global_mhi)
mufl.p.ma<-modAvg(aic.tab=mufl_results,param="p",index = 1:nrow(mufl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mufl.psi.ma,file="mhi_mufl_psi.csv",sep=",")
write.table(mufl.p.ma,file="mhi_mufl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MUMI")
getwd()

mumi_count<-read.csv("MUMI_count.csv")

mumi_count<-data.frame(mumi_count,row.names = 1)

mumi<-createPao(data=mumi_count,unitcov=hab,survcov=obs)

is.pao(mumi)

names(mumi)
class(mumi)

mumi$unitcov
mumi$survcov

mod1_mumi<-occMod(model=list(psi~1,p~1),data=mumi,type="so")
mod2_mumi<-occMod(model=list(psi~Lat,p~1),data=mumi,type="so")
mod3_mumi<-occMod(model=list(psi~Long,p~1),data=mumi,type="so")
mod4_mumi<-occMod(model=list(psi~Lat+Long,p~1),data=mumi,type="so")
mod5_mumi<-occMod(model=list(psi~Hab,p~1),data=mumi,type="so")
mod6_mumi<-occMod(model=list(psi~Hab+Depth,p~1),data=mumi,type="so")
mod7_mumi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mumi,type="so")
mod8_mumi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mumi,type="so")
mod9_mumi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mumi,type="so")
mod10_mumi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mumi,type="so")
mod11_mumi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mumi,type="so")
mod12_mumi<-occMod(model=list(psi~1,p~Effort),data=mumi,type="so")
mod13_mumi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mumi,type="so")
mod14_mumi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mumi,type="so")
mod15_mumi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mumi,type="so")
mod16_mumi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mumi,type="so")
mod17_mumi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mumi,type="so")
mod18_mumi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mumi,type="so")
mod19_mumi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mumi,type="so")
mod20_mumi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mumi,type="so")

mumi_models<-list(mod1_mumi,mod2_mumi,mod3_mumi,mod4_mumi,mod5_mumi,mod6_mumi,mod7_mumi,mod8_mumi,mod9_mumi,mod10_mumi,mod11_mumi,mod12_mumi,mod13_mumi,mod14_mumi,mod15_mumi,mod16_mumi,mod17_mumi,mod18_mumi,mod19_mumi,mod20_mumi)
mumi_results<-createAicTable(mumi_models)
summary(mumi_results)
capture.output(mumi_results,file="mhi_mumi.txt")

write.table((mumi_results[["table"]]),file = "mhi_mumi_AICTable.csv",sep = ",")

mumi.psi.ma<-modAvg(aic.tab=mumi_results,param="psi",index = 1:nrow(mumi_results$table),conf = 0.95,predict = F,global_mhi)
mumi.p.ma<-modAvg(aic.tab=mumi_results,param="p",index = 1:nrow(mumi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mumi.psi.ma,file="mhi_mumi_psi.csv",sep=",")
write.table(mumi.p.ma,file="mhi_mumi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MUPF")
getwd()

mupf_count<-read.csv("MUPF_count.csv")

mupf_count<-data.frame(mupf_count,row.names = 1)

mupf<-createPao(data=mupf_count,unitcov=hab,survcov=obs)

is.pao(mupf)

names(mupf)
class(mupf)

mupf$unitcov
mupf$survcov

mod1_mupf<-occMod(model=list(psi~1,p~1),data=mupf,type="so")
mod2_mupf<-occMod(model=list(psi~Lat,p~1),data=mupf,type="so")
mod3_mupf<-occMod(model=list(psi~Long,p~1),data=mupf,type="so")
mod4_mupf<-occMod(model=list(psi~Lat+Long,p~1),data=mupf,type="so")
mod5_mupf<-occMod(model=list(psi~Hab,p~1),data=mupf,type="so")
mod6_mupf<-occMod(model=list(psi~Hab+Depth,p~1),data=mupf,type="so")
mod7_mupf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mupf,type="so")
mod8_mupf<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mupf,type="so")
mod9_mupf<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mupf,type="so")
mod10_mupf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mupf,type="so")
mod11_mupf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mupf,type="so")
mod12_mupf<-occMod(model=list(psi~1,p~Effort),data=mupf,type="so")
mod13_mupf<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mupf,type="so")
mod14_mupf<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mupf,type="so")
mod15_mupf<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mupf,type="so")
mod16_mupf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mupf,type="so")
mod17_mupf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mupf,type="so")
mod18_mupf<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mupf,type="so")
mod19_mupf<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mupf,type="so")
mod20_mupf<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mupf,type="so")

mupf_models<-list(mod1_mupf,mod2_mupf,mod3_mupf,mod4_mupf,mod5_mupf,mod6_mupf,mod7_mupf,mod8_mupf,mod9_mupf,mod10_mupf,mod11_mupf,mod12_mupf,mod13_mupf,mod14_mupf,mod15_mupf,mod16_mupf,mod17_mupf,mod18_mupf,mod19_mupf,mod20_mupf)
mupf_results<-createAicTable(mupf_models)
summary(mupf_results)
capture.output(mupf_results,file="mhi_mupf.txt")

write.table((mupf_results[["table"]]),file = "mhi_mupf_AICTable.csv",sep = ",")

mupf.psi.ma<-modAvg(aic.tab=mupf_results,param="psi",index = 1:nrow(mupf_results$table),conf = 0.95,predict = F,global_mhi)
mupf.p.ma<-modAvg(aic.tab=mupf_results,param="p",index = 1:nrow(mupf_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mupf.psi.ma,file="mhi_mupf_psi.csv",sep=",")
write.table(mupf.p.ma,file="mhi_mupf_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MUVA")
getwd()

muva_count<-read.csv("MUVA_count.csv")

muva_count<-data.frame(muva_count,row.names = 1)

muva<-createPao(data=muva_count,unitcov=hab,survcov=obs)

is.pao(muva)

names(muva)
class(muva)

muva$unitcov
muva$survcov

mod1_muva<-occMod(model=list(psi~1,p~1),data=muva,type="so")
mod2_muva<-occMod(model=list(psi~Lat,p~1),data=muva,type="so")
mod3_muva<-occMod(model=list(psi~Long,p~1),data=muva,type="so")
mod4_muva<-occMod(model=list(psi~Lat+Long,p~1),data=muva,type="so")
mod5_muva<-occMod(model=list(psi~Hab,p~1),data=muva,type="so")
mod6_muva<-occMod(model=list(psi~Hab+Depth,p~1),data=muva,type="so")
mod7_muva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=muva,type="so")
mod8_muva<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=muva,type="so")
mod9_muva<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=muva,type="so")
mod10_muva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=muva,type="so")
mod11_muva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=muva,type="so")
mod12_muva<-occMod(model=list(psi~1,p~Effort),data=muva,type="so")
mod13_muva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=muva,type="so")
mod14_muva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=muva,type="so")
mod15_muva<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=muva,type="so")
mod16_muva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=muva,type="so")
mod17_muva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=muva,type="so")
mod18_muva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=muva,type="so")
mod19_muva<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=muva,type="so")
mod20_muva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=muva,type="so")

muva_models<-list(mod1_muva,mod2_muva,mod3_muva,mod4_muva,mod5_muva,mod6_muva,mod7_muva,mod8_muva,mod9_muva,mod10_muva,mod11_muva,mod12_muva,mod13_muva,mod14_muva,mod15_muva,mod16_muva,mod17_muva,mod18_muva,mod19_muva,mod20_muva)
muva_results<-createAicTable(muva_models)
summary(muva_results)
capture.output(muva_results,file="mhi_muva.txt")

write.table((muva_results[["table"]]),file = "mhi_muva_AICTable.csv",sep = ",")

muva.psi.ma<-modAvg(aic.tab=muva_results,param="psi",index = 1:nrow(muva_results$table),conf = 0.95,predict = F,global_mhi)
muva.p.ma<-modAvg(aic.tab=muva_results,param="p",index = 1:nrow(muva_results$table),conf = 0.95,predict = F,global_mhi)

write.table(muva.psi.ma,file="mhi_muva_psi.csv",sep=",")
write.table(muva.p.ma,file="mhi_muva_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MYAM")
getwd()

myam_count<-read.csv("MYAM_count.csv")

myam_count<-data.frame(myam_count,row.names = 1)

myam<-createPao(data=myam_count,unitcov=hab,survcov=obs)

is.pao(myam)

names(myam)
class(myam)

myam$unitcov
myam$survcov

mod1_myam<-occMod(model=list(psi~1,p~1),data=myam,type="so")
mod2_myam<-occMod(model=list(psi~Lat,p~1),data=myam,type="so")
mod3_myam<-occMod(model=list(psi~Long,p~1),data=myam,type="so")
mod4_myam<-occMod(model=list(psi~Lat+Long,p~1),data=myam,type="so")
mod5_myam<-occMod(model=list(psi~Hab,p~1),data=myam,type="so")
mod6_myam<-occMod(model=list(psi~Hab+Depth,p~1),data=myam,type="so")
mod7_myam<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=myam,type="so")
mod8_myam<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=myam,type="so")
mod9_myam<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=myam,type="so")
mod10_myam<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=myam,type="so")
mod11_myam<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=myam,type="so")
mod12_myam<-occMod(model=list(psi~1,p~Effort),data=myam,type="so")
mod13_myam<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=myam,type="so")
mod14_myam<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=myam,type="so")
mod15_myam<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=myam,type="so")
mod16_myam<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=myam,type="so")
mod17_myam<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=myam,type="so")
mod18_myam<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=myam,type="so")
mod19_myam<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=myam,type="so")
mod20_myam<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=myam,type="so")

myam_models<-list(mod1_myam,mod2_myam,mod3_myam,mod4_myam,mod5_myam,mod6_myam,mod7_myam,mod8_myam,mod9_myam,mod10_myam,mod11_myam,mod12_myam,mod13_myam,mod14_myam,mod15_myam,mod16_myam,mod17_myam,mod18_myam,mod19_myam,mod20_myam)
myam_results<-createAicTable(myam_models)
summary(myam_results)
capture.output(myam_results,file="mhi_myam.txt")

write.table((myam_results[["table"]]),file = "mhi_myam_AICTable.csv",sep = ",")

myam.psi.ma<-modAvg(aic.tab=myam_results,param="psi",index = 1:nrow(myam_results$table),conf = 0.95,predict = F,global_mhi)
myam.p.ma<-modAvg(aic.tab=myam_results,param="p",index = 1:nrow(myam_results$table),conf = 0.95,predict = F,global_mhi)

write.table(myam.psi.ma,file="mhi_myam_psi.csv",sep=",")
write.table(myam.p.ma,file="mhi_myam_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MYBE")
getwd()

mybe_count<-read.csv("MYBE_count.csv")

mybe_count<-data.frame(mybe_count,row.names = 1)

mybe<-createPao(data=mybe_count,unitcov=hab,survcov=obs)

is.pao(mybe)

names(mybe)
class(mybe)

mybe$unitcov
mybe$survcov

mod1_mybe<-occMod(model=list(psi~1,p~1),data=mybe,type="so")
mod2_mybe<-occMod(model=list(psi~Lat,p~1),data=mybe,type="so")
mod3_mybe<-occMod(model=list(psi~Long,p~1),data=mybe,type="so")
mod4_mybe<-occMod(model=list(psi~Lat+Long,p~1),data=mybe,type="so")
mod5_mybe<-occMod(model=list(psi~Hab,p~1),data=mybe,type="so")
mod6_mybe<-occMod(model=list(psi~Hab+Depth,p~1),data=mybe,type="so")
mod7_mybe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mybe,type="so")
mod8_mybe<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mybe,type="so")
mod9_mybe<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mybe,type="so")
mod10_mybe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mybe,type="so")
mod11_mybe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mybe,type="so")
mod12_mybe<-occMod(model=list(psi~1,p~Effort),data=mybe,type="so")
mod13_mybe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mybe,type="so")
mod14_mybe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mybe,type="so")
mod15_mybe<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mybe,type="so")
mod16_mybe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mybe,type="so")
mod17_mybe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mybe,type="so")
mod18_mybe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mybe,type="so")
mod19_mybe<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mybe,type="so")
mod20_mybe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mybe,type="so")

mybe_models<-list(mod1_mybe,mod2_mybe,mod3_mybe,mod4_mybe,mod5_mybe,mod6_mybe,mod7_mybe,mod8_mybe,mod9_mybe,mod10_mybe,mod11_mybe,mod12_mybe,mod13_mybe,mod14_mybe,mod15_mybe,mod16_mybe,mod17_mybe,mod18_mybe,mod19_mybe,mod20_mybe)
mybe_results<-createAicTable(mybe_models)
summary(mybe_results)
capture.output(mybe_results,file="mhi_mybe.txt")

write.table((mybe_results[["table"]]),file = "mhi_mybe_AICTable.csv",sep = ",")

mybe.psi.ma<-modAvg(aic.tab=mybe_results,param="psi",index = 1:nrow(mybe_results$table),conf = 0.95,predict = F,global_mhi)
mybe.p.ma<-modAvg(aic.tab=mybe_results,param="p",index = 1:nrow(mybe_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mybe.psi.ma,file="mhi_mybe_psi.csv",sep=",")
write.table(mybe.p.ma,file="mhi_mybe_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MYKU")
getwd()

myku_count<-read.csv("MYKU_count.csv")

myku_count<-data.frame(myku_count,row.names = 1)

myku<-createPao(data=myku_count,unitcov=hab,survcov=obs)

is.pao(myku)

names(myku)
class(myku)

myku$unitcov
myku$survcov

mod1_myku<-occMod(model=list(psi~1,p~1),data=myku,type="so")
mod2_myku<-occMod(model=list(psi~Lat,p~1),data=myku,type="so")
mod3_myku<-occMod(model=list(psi~Long,p~1),data=myku,type="so")
mod4_myku<-occMod(model=list(psi~Lat+Long,p~1),data=myku,type="so")
mod5_myku<-occMod(model=list(psi~Hab,p~1),data=myku,type="so")
mod6_myku<-occMod(model=list(psi~Hab+Depth,p~1),data=myku,type="so")
mod7_myku<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=myku,type="so")
mod8_myku<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=myku,type="so")
mod9_myku<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=myku,type="so")
mod10_myku<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=myku,type="so")
mod11_myku<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=myku,type="so")
mod12_myku<-occMod(model=list(psi~1,p~Effort),data=myku,type="so")
mod13_myku<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=myku,type="so")
mod14_myku<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=myku,type="so")
mod15_myku<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=myku,type="so")
mod16_myku<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=myku,type="so")
mod17_myku<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=myku,type="so")
mod18_myku<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=myku,type="so")
mod19_myku<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=myku,type="so")
mod20_myku<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=myku,type="so")

myku_models<-list(mod1_myku,mod2_myku,mod3_myku,mod4_myku,mod5_myku,mod6_myku,mod7_myku,mod8_myku,mod9_myku,mod10_myku,mod11_myku,mod12_myku,mod13_myku,mod14_myku,mod15_myku,mod16_myku,mod17_myku,mod18_myku,mod19_myku,mod20_myku)
myku_results<-createAicTable(myku_models)
summary(myku_results)
capture.output(myku_results,file="mhi_myku.txt")

write.table((myku_results[["table"]]),file = "mhi_myku_AICTable.csv",sep = ",")

myku.psi.ma<-modAvg(aic.tab=myku_results,param="psi",index = 1:nrow(myku_results$table),conf = 0.95,predict = F,global_mhi)
myku.p.ma<-modAvg(aic.tab=myku_results,param="p",index = 1:nrow(myku_results$table),conf = 0.95,predict = F,global_mhi)

write.table(myku.psi.ma,file="mhi_myku_psi.csv",sep=",")
write.table(myku.p.ma,file="mhi_myku_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MYMA")
getwd()

myma_count<-read.csv("MYMA_count.csv")

myma_count<-data.frame(myma_count,row.names = 1)

myma<-createPao(data=myma_count,unitcov=hab,survcov=obs)

is.pao(myma)

names(myma)
class(myma)

myma$unitcov
myma$survcov

mod1_myma<-occMod(model=list(psi~1,p~1),data=myma,type="so")
mod2_myma<-occMod(model=list(psi~Lat,p~1),data=myma,type="so")
mod3_myma<-occMod(model=list(psi~Long,p~1),data=myma,type="so")
mod4_myma<-occMod(model=list(psi~Lat+Long,p~1),data=myma,type="so")
mod5_myma<-occMod(model=list(psi~Hab,p~1),data=myma,type="so")
mod6_myma<-occMod(model=list(psi~Hab+Depth,p~1),data=myma,type="so")
mod7_myma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=myma,type="so")
mod8_myma<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=myma,type="so")
mod9_myma<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=myma,type="so")
mod10_myma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=myma,type="so")
mod11_myma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=myma,type="so")
mod12_myma<-occMod(model=list(psi~1,p~Effort),data=myma,type="so")
mod13_myma<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=myma,type="so")
mod14_myma<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=myma,type="so")
mod15_myma<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=myma,type="so")
mod16_myma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=myma,type="so")
mod17_myma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=myma,type="so")
mod18_myma<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=myma,type="so")
mod19_myma<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=myma,type="so")
mod20_myma<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=myma,type="so")

myma_models<-list(mod1_myma,mod2_myma,mod3_myma,mod4_myma,mod5_myma,mod6_myma,mod7_myma,mod8_myma,mod9_myma,mod10_myma,mod11_myma,mod12_myma,mod13_myma,mod14_myma,mod15_myma,mod16_myma,mod17_myma,mod18_myma,mod19_myma,mod20_myma)
myma_results<-createAicTable(myma_models)
summary(myma_results)
capture.output(myma_results,file="mhi_myma.txt")

write.table((myma_results[["table"]]),file = "mhi_myma_AICTable.csv",sep = ",")

myma.psi.ma<-modAvg(aic.tab=myma_results,param="psi",index = 1:nrow(myma_results$table),conf = 0.95,predict = F,global_mhi)
myma.p.ma<-modAvg(aic.tab=myma_results,param="p",index = 1:nrow(myma_results$table),conf = 0.95,predict = F,global_mhi)

write.table(myma.psi.ma,file="mhi_myma_psi.csv",sep=",")
write.table(myma.p.ma,file="mhi_myma_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MYSP")
getwd()

mysp_count<-read.csv("MYSP_count.csv")

mysp_count<-data.frame(mysp_count,row.names = 1)

mysp<-createPao(data=mysp_count,unitcov=hab,survcov=obs)

is.pao(mysp)

names(mysp)
class(mysp)

mysp$unitcov
mysp$survcov

mod1_mysp<-occMod(model=list(psi~1,p~1),data=mysp,type="so")
mod2_mysp<-occMod(model=list(psi~Lat,p~1),data=mysp,type="so")
mod3_mysp<-occMod(model=list(psi~Long,p~1),data=mysp,type="so")
mod4_mysp<-occMod(model=list(psi~Lat+Long,p~1),data=mysp,type="so")
mod5_mysp<-occMod(model=list(psi~Hab,p~1),data=mysp,type="so")
mod6_mysp<-occMod(model=list(psi~Hab+Depth,p~1),data=mysp,type="so")
mod7_mysp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=mysp,type="so")
mod8_mysp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=mysp,type="so")
mod9_mysp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=mysp,type="so")
mod10_mysp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mysp,type="so")
mod11_mysp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mysp,type="so")
mod12_mysp<-occMod(model=list(psi~1,p~Effort),data=mysp,type="so")
mod13_mysp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mysp,type="so")
mod14_mysp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=mysp,type="so")
mod15_mysp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=mysp,type="so")
mod16_mysp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=mysp,type="so")
mod17_mysp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=mysp,type="so")
mod18_mysp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=mysp,type="so")
mod19_mysp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=mysp,type="so")
mod20_mysp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=mysp,type="so")

mysp_models<-list(mod1_mysp,mod2_mysp,mod3_mysp,mod4_mysp,mod5_mysp,mod6_mysp,mod7_mysp,mod8_mysp,mod9_mysp,mod10_mysp,mod11_mysp,mod12_mysp,mod13_mysp,mod14_mysp,mod15_mysp,mod16_mysp,mod17_mysp,mod18_mysp,mod19_mysp,mod20_mysp)
mysp_results<-createAicTable(mysp_models)
summary(mysp_results)
capture.output(mysp_results,file="mhi_mysp.txt")

write.table((mysp_results[["table"]]),file = "mhi_mysp_AICTable.csv",sep = ",")

mysp.psi.ma<-modAvg(aic.tab=mysp_results,param="psi",index = 1:nrow(mysp_results$table),conf = 0.95,predict = F,global_mhi)
mysp.p.ma<-modAvg(aic.tab=mysp_results,param="p",index = 1:nrow(mysp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(mysp.psi.ma,file="mhi_mysp_psi.csv",sep=",")
write.table(mysp.p.ma,file="mhi_mysp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/MYVI")
getwd()

myvi_count<-read.csv("MYVI_count.csv")

myvi_count<-data.frame(myvi_count,row.names = 1)

myvi<-createPao(data=myvi_count,unitcov=hab,survcov=obs)

is.pao(myvi)

names(myvi)
class(myvi)

myvi$unitcov
myvi$survcov

mod1_myvi<-occMod(model=list(psi~1,p~1),data=myvi,type="so")
mod2_myvi<-occMod(model=list(psi~Lat,p~1),data=myvi,type="so")
mod3_myvi<-occMod(model=list(psi~Long,p~1),data=myvi,type="so")
mod4_myvi<-occMod(model=list(psi~Lat+Long,p~1),data=myvi,type="so")
mod5_myvi<-occMod(model=list(psi~Hab,p~1),data=myvi,type="so")
mod6_myvi<-occMod(model=list(psi~Hab+Depth,p~1),data=myvi,type="so")
mod7_myvi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=myvi,type="so")
mod8_myvi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=myvi,type="so")
mod9_myvi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=myvi,type="so")
mod10_myvi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=myvi,type="so")
mod11_myvi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=myvi,type="so")
mod12_myvi<-occMod(model=list(psi~1,p~Effort),data=myvi,type="so")
mod13_myvi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=myvi,type="so")
mod14_myvi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=myvi,type="so")
mod15_myvi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=myvi,type="so")
mod16_myvi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=myvi,type="so")
mod17_myvi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=myvi,type="so")
mod18_myvi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=myvi,type="so")
mod19_myvi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=myvi,type="so")
mod20_myvi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=myvi,type="so")

myvi_models<-list(mod1_myvi,mod2_myvi,mod3_myvi,mod4_myvi,mod5_myvi,mod6_myvi,mod7_myvi,mod8_myvi,mod9_myvi,mod10_myvi,mod11_myvi,mod12_myvi,mod13_myvi,mod14_myvi,mod15_myvi,mod16_myvi,mod17_myvi,mod18_myvi,mod19_myvi,mod20_myvi)
myvi_results<-createAicTable(myvi_models)
summary(myvi_results)
capture.output(myvi_results,file="mhi_myvi.txt")

write.table((myvi_results[["table"]]),file = "mhi_myvi_AICTable.csv",sep = ",")

myvi.psi.ma<-modAvg(aic.tab=myvi_results,param="psi",index = 1:nrow(myvi_results$table),conf = 0.95,predict = F,global_mhi)
myvi.p.ma<-modAvg(aic.tab=myvi_results,param="p",index = 1:nrow(myvi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(myvi.psi.ma,file="mhi_myvi_psi.csv",sep=",")
write.table(myvi.p.ma,file="mhi_myvi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NAAN")
getwd()

naan_count<-read.csv("NAAN_count.csv")

naan_count<-data.frame(naan_count,row.names = 1)

naan<-createPao(data=naan_count,unitcov=hab,survcov=obs)

is.pao(naan)

names(naan)
class(naan)

naan$unitcov
naan$survcov

mod1_naan<-occMod(model=list(psi~1,p~1),data=naan,type="so")
mod2_naan<-occMod(model=list(psi~Lat,p~1),data=naan,type="so")
mod3_naan<-occMod(model=list(psi~Long,p~1),data=naan,type="so")
mod4_naan<-occMod(model=list(psi~Lat+Long,p~1),data=naan,type="so")
mod5_naan<-occMod(model=list(psi~Hab,p~1),data=naan,type="so")
mod6_naan<-occMod(model=list(psi~Hab+Depth,p~1),data=naan,type="so")
mod7_naan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=naan,type="so")
mod8_naan<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=naan,type="so")
mod9_naan<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=naan,type="so")
mod10_naan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=naan,type="so")
mod11_naan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=naan,type="so")
mod12_naan<-occMod(model=list(psi~1,p~Effort),data=naan,type="so")
mod13_naan<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=naan,type="so")
mod14_naan<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=naan,type="so")
mod15_naan<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=naan,type="so")
mod16_naan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=naan,type="so")
mod17_naan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=naan,type="so")
mod18_naan<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=naan,type="so")
mod19_naan<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=naan,type="so")
mod20_naan<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=naan,type="so")

naan_models<-list(mod1_naan,mod2_naan,mod3_naan,mod4_naan,mod5_naan,mod6_naan,mod7_naan,mod8_naan,mod9_naan,mod10_naan,mod11_naan,mod12_naan,mod13_naan,mod14_naan,mod15_naan,mod16_naan,mod17_naan,mod18_naan,mod19_naan,mod20_naan)
naan_results<-createAicTable(naan_models)
summary(naan_results)
capture.output(naan_results,file="mhi_naan.txt")

write.table((naan_results[["table"]]),file = "mhi_naan_AICTable.csv",sep = ",")

naan.psi.ma<-modAvg(aic.tab=naan_results,param="psi",index = 1:nrow(naan_results$table),conf = 0.95,predict = F,global_mhi)
naan.p.ma<-modAvg(aic.tab=naan_results,param="p",index = 1:nrow(naan_results$table),conf = 0.95,predict = F,global_mhi)

write.table(naan.psi.ma,file="mhi_naan_psi.csv",sep=",")
write.table(naan.p.ma,file="mhi_naan_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NABR")
getwd()

nabr_count<-read.csv("NABR_count.csv")

nabr_count<-data.frame(nabr_count,row.names = 1)

nabr<-createPao(data=nabr_count,unitcov=hab,survcov=obs)

is.pao(nabr)

names(nabr)
class(nabr)

nabr$unitcov
nabr$survcov

mod1_nabr<-occMod(model=list(psi~1,p~1),data=nabr,type="so")
mod2_nabr<-occMod(model=list(psi~Lat,p~1),data=nabr,type="so")
mod3_nabr<-occMod(model=list(psi~Long,p~1),data=nabr,type="so")
mod4_nabr<-occMod(model=list(psi~Lat+Long,p~1),data=nabr,type="so")
mod5_nabr<-occMod(model=list(psi~Hab,p~1),data=nabr,type="so")
mod6_nabr<-occMod(model=list(psi~Hab+Depth,p~1),data=nabr,type="so")
mod7_nabr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=nabr,type="so")
mod8_nabr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=nabr,type="so")
mod9_nabr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=nabr,type="so")
mod10_nabr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nabr,type="so")
mod11_nabr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nabr,type="so")
mod12_nabr<-occMod(model=list(psi~1,p~Effort),data=nabr,type="so")
mod13_nabr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nabr,type="so")
mod14_nabr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=nabr,type="so")
mod15_nabr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=nabr,type="so")
mod16_nabr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nabr,type="so")
mod17_nabr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=nabr,type="so")
mod18_nabr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nabr,type="so")
mod19_nabr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nabr,type="so")
mod20_nabr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=nabr,type="so")

nabr_models<-list(mod1_nabr,mod2_nabr,mod3_nabr,mod4_nabr,mod5_nabr,mod6_nabr,mod7_nabr,mod8_nabr,mod9_nabr,mod10_nabr,mod11_nabr,mod12_nabr,mod13_nabr,mod14_nabr,mod15_nabr,mod16_nabr,mod17_nabr,mod18_nabr,mod19_nabr,mod20_nabr)
nabr_results<-createAicTable(nabr_models)
summary(nabr_results)
capture.output(nabr_results,file="mhi_nabr.txt")

write.table((nabr_results[["table"]]),file = "mhi_nabr_AICTable.csv",sep = ",")

nabr.psi.ma<-modAvg(aic.tab=nabr_results,param="psi",index = 1:nrow(nabr_results$table),conf = 0.95,predict = F,global_mhi)
nabr.p.ma<-modAvg(aic.tab=nabr_results,param="p",index = 1:nrow(nabr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(nabr.psi.ma,file="mhi_nabr_psi.csv",sep=",")
write.table(nabr.p.ma,file="mhi_nabr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NAHE")
getwd()

nahe_count<-read.csv("NAHE_count.csv")

nahe_count<-data.frame(nahe_count,row.names = 1)

nahe<-createPao(data=nahe_count,unitcov=hab,survcov=obs)

is.pao(nahe)

names(nahe)
class(nahe)

nahe$unitcov
nahe$survcov

mod1_nahe<-occMod(model=list(psi~1,p~1),data=nahe,type="so")
mod2_nahe<-occMod(model=list(psi~Lat,p~1),data=nahe,type="so")
mod3_nahe<-occMod(model=list(psi~Long,p~1),data=nahe,type="so")
mod4_nahe<-occMod(model=list(psi~Lat+Long,p~1),data=nahe,type="so")
mod5_nahe<-occMod(model=list(psi~Hab,p~1),data=nahe,type="so")
mod6_nahe<-occMod(model=list(psi~Hab+Depth,p~1),data=nahe,type="so")
mod7_nahe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=nahe,type="so")
mod8_nahe<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=nahe,type="so")
mod9_nahe<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=nahe,type="so")
mod10_nahe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nahe,type="so")
mod11_nahe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nahe,type="so")
mod12_nahe<-occMod(model=list(psi~1,p~Effort),data=nahe,type="so")
mod13_nahe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nahe,type="so")
mod14_nahe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=nahe,type="so")
mod15_nahe<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=nahe,type="so")
mod16_nahe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nahe,type="so")
mod17_nahe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=nahe,type="so")
mod18_nahe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nahe,type="so")
mod19_nahe<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nahe,type="so")
mod20_nahe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=nahe,type="so")

nahe_models<-list(mod1_nahe,mod2_nahe,mod3_nahe,mod4_nahe,mod5_nahe,mod6_nahe,mod7_nahe,mod8_nahe,mod9_nahe,mod10_nahe,mod11_nahe,mod12_nahe,mod13_nahe,mod14_nahe,mod15_nahe,mod16_nahe,mod17_nahe,mod18_nahe,mod19_nahe,mod20_nahe)
nahe_results<-createAicTable(nahe_models)
summary(nahe_results)
capture.output(nahe_results,file="mhi_nahe.txt")

write.table((nahe_results[["table"]]),file = "mhi_nahe_AICTable.csv",sep = ",")

nahe.psi.ma<-modAvg(aic.tab=nahe_results,param="psi",index = 1:nrow(nahe_results$table),conf = 0.95,predict = F,global_mhi)
nahe.p.ma<-modAvg(aic.tab=nahe_results,param="p",index = 1:nrow(nahe_results$table),conf = 0.95,predict = F,global_mhi)

write.table(nahe.psi.ma,file="mhi_nahe_psi.csv",sep=",")
write.table(nahe.p.ma,file="mhi_nahe_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NALI")
getwd()

nali_count<-read.csv("NALI_count.csv")

nali_count<-data.frame(nali_count,row.names = 1)

nali<-createPao(data=nali_count,unitcov=hab,survcov=obs)

is.pao(nali)

names(nali)
class(nali)

nali$unitcov
nali$survcov

mod1_nali<-occMod(model=list(psi~1,p~1),data=nali,type="so")
mod2_nali<-occMod(model=list(psi~Lat,p~1),data=nali,type="so")
mod3_nali<-occMod(model=list(psi~Long,p~1),data=nali,type="so")
mod4_nali<-occMod(model=list(psi~Lat+Long,p~1),data=nali,type="so")
mod5_nali<-occMod(model=list(psi~Hab,p~1),data=nali,type="so")
mod6_nali<-occMod(model=list(psi~Hab+Depth,p~1),data=nali,type="so")
mod7_nali<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=nali,type="so")
mod8_nali<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=nali,type="so")
mod9_nali<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=nali,type="so")
mod10_nali<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nali,type="so")
mod11_nali<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nali,type="so")
mod12_nali<-occMod(model=list(psi~1,p~Effort),data=nali,type="so")
mod13_nali<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nali,type="so")
mod14_nali<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=nali,type="so")
mod15_nali<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=nali,type="so")
mod16_nali<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nali,type="so")
mod17_nali<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=nali,type="so")
mod18_nali<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nali,type="so")
mod19_nali<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nali,type="so")
mod20_nali<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=nali,type="so")

nali_models<-list(mod1_nali,mod2_nali,mod3_nali,mod4_nali,mod5_nali,mod6_nali,mod7_nali,mod8_nali,mod9_nali,mod10_nali,mod11_nali,mod12_nali,mod13_nali,mod14_nali,mod15_nali,mod16_nali,mod17_nali,mod18_nali,mod19_nali,mod20_nali)
nali_results<-createAicTable(nali_models)
summary(nali_results)
capture.output(nali_results,file="mhi_nali.txt")

write.table((nali_results[["table"]]),file = "mhi_nali_AICTable.csv",sep = ",")

nali.psi.ma<-modAvg(aic.tab=nali_results,param="psi",index = 1:nrow(nali_results$table),conf = 0.95,predict = F,global_mhi)
nali.p.ma<-modAvg(aic.tab=nali_results,param="p",index = 1:nrow(nali_results$table),conf = 0.95,predict = F,global_mhi)

write.table(nali.psi.ma,file="mhi_nali_psi.csv",sep=",")
write.table(nali.p.ma,file="mhi_nali_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NASP")
getwd()

nasp_count<-read.csv("NASP_count.csv")

nasp_count<-data.frame(nasp_count,row.names = 1)

nasp<-createPao(data=nasp_count,unitcov=hab,survcov=obs)

is.pao(nasp)

names(nasp)
class(nasp)

nasp$unitcov
nasp$survcov

mod1_nasp<-occMod(model=list(psi~1,p~1),data=nasp,type="so")
mod2_nasp<-occMod(model=list(psi~Lat,p~1),data=nasp,type="so")
mod3_nasp<-occMod(model=list(psi~Long,p~1),data=nasp,type="so")
mod4_nasp<-occMod(model=list(psi~Lat+Long,p~1),data=nasp,type="so")
mod5_nasp<-occMod(model=list(psi~Hab,p~1),data=nasp,type="so")
mod6_nasp<-occMod(model=list(psi~Hab+Depth,p~1),data=nasp,type="so")
mod7_nasp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=nasp,type="so")
mod8_nasp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=nasp,type="so")
mod9_nasp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=nasp,type="so")
mod10_nasp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nasp,type="so")
mod11_nasp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nasp,type="so")
mod12_nasp<-occMod(model=list(psi~1,p~Effort),data=nasp,type="so")
mod13_nasp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nasp,type="so")
mod14_nasp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=nasp,type="so")
mod15_nasp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=nasp,type="so")
mod16_nasp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nasp,type="so")
mod17_nasp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=nasp,type="so")
mod18_nasp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nasp,type="so")
mod19_nasp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nasp,type="so")
mod20_nasp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=nasp,type="so")

nasp_models<-list(mod1_nasp,mod2_nasp,mod3_nasp,mod4_nasp,mod5_nasp,mod6_nasp,mod7_nasp,mod8_nasp,mod9_nasp,mod10_nasp,mod11_nasp,mod12_nasp,mod13_nasp,mod14_nasp,mod15_nasp,mod16_nasp,mod17_nasp,mod18_nasp,mod19_nasp,mod20_nasp)
nasp_results<-createAicTable(nasp_models)
summary(nasp_results)
capture.output(nasp_results,file="mhi_nasp.txt")

write.table((nasp_results[["table"]]),file = "mhi_nasp_AICTable.csv",sep = ",")

nasp.psi.ma<-modAvg(aic.tab=nasp_results,param="psi",index = 1:nrow(nasp_results$table),conf = 0.95,predict = F,global_mhi)
nasp.p.ma<-modAvg(aic.tab=nasp_results,param="p",index = 1:nrow(nasp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(nasp.psi.ma,file="mhi_nasp_psi.csv",sep=",")
write.table(nasp.p.ma,file="mhi_nasp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NAUN")
getwd()

naun_count<-read.csv("NAUN_count.csv")

naun_count<-data.frame(naun_count,row.names = 1)

naun<-createPao(data=naun_count,unitcov=hab,survcov=obs)

is.pao(naun)

names(naun)
class(naun)

naun$unitcov
naun$survcov

mod1_naun<-occMod(model=list(psi~1,p~1),data=naun,type="so")
mod2_naun<-occMod(model=list(psi~Lat,p~1),data=naun,type="so")
mod3_naun<-occMod(model=list(psi~Long,p~1),data=naun,type="so")
mod4_naun<-occMod(model=list(psi~Lat+Long,p~1),data=naun,type="so")
mod5_naun<-occMod(model=list(psi~Hab,p~1),data=naun,type="so")
mod6_naun<-occMod(model=list(psi~Hab+Depth,p~1),data=naun,type="so")
mod7_naun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=naun,type="so")
mod8_naun<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=naun,type="so")
mod9_naun<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=naun,type="so")
mod10_naun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=naun,type="so")
mod11_naun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=naun,type="so")
mod12_naun<-occMod(model=list(psi~1,p~Effort),data=naun,type="so")
mod13_naun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=naun,type="so")
mod14_naun<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=naun,type="so")
mod15_naun<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=naun,type="so")
mod16_naun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=naun,type="so")
mod17_naun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=naun,type="so")
mod18_naun<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=naun,type="so")
mod19_naun<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=naun,type="so")
mod20_naun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=naun,type="so")

naun_models<-list(mod1_naun,mod2_naun,mod3_naun,mod4_naun,mod5_naun,mod6_naun,mod7_naun,mod8_naun,mod9_naun,mod10_naun,mod11_naun,mod12_naun,mod13_naun,mod14_naun,mod15_naun,mod16_naun,mod17_naun,mod18_naun,mod19_naun,mod20_naun)
naun_results<-createAicTable(naun_models)
summary(naun_results)
capture.output(naun_results,file="mhi_naun.txt")

write.table((naun_results[["table"]]),file = "mhi_naun_AICTable.csv",sep = ",")

naun.psi.ma<-modAvg(aic.tab=naun_results,param="psi",index = 1:nrow(naun_results$table),conf = 0.95,predict = F,global_mhi)
naun.p.ma<-modAvg(aic.tab=naun_results,param="p",index = 1:nrow(naun_results$table),conf = 0.95,predict = F,global_mhi)

write.table(naun.psi.ma,file="mhi_naun_psi.csv",sep=",")
write.table(naun.p.ma,file="mhi_naun_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NEAU")
getwd()

neau_count<-read.csv("NEAU_count.csv")

neau_count<-data.frame(neau_count,row.names = 1)

neau<-createPao(data=neau_count,unitcov=hab,survcov=obs)

is.pao(neau)

names(neau)
class(neau)

neau$unitcov
neau$survcov

mod1_neau<-occMod(model=list(psi~1,p~1),data=neau,type="so")
mod2_neau<-occMod(model=list(psi~Lat,p~1),data=neau,type="so")
mod3_neau<-occMod(model=list(psi~Long,p~1),data=neau,type="so")
mod4_neau<-occMod(model=list(psi~Lat+Long,p~1),data=neau,type="so")
mod5_neau<-occMod(model=list(psi~Hab,p~1),data=neau,type="so")
mod6_neau<-occMod(model=list(psi~Hab+Depth,p~1),data=neau,type="so")
mod7_neau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=neau,type="so")
mod8_neau<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=neau,type="so")
mod9_neau<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=neau,type="so")
mod10_neau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=neau,type="so")
mod11_neau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=neau,type="so")
mod12_neau<-occMod(model=list(psi~1,p~Effort),data=neau,type="so")
mod13_neau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=neau,type="so")
mod14_neau<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=neau,type="so")
mod15_neau<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=neau,type="so")
mod16_neau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=neau,type="so")
mod17_neau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=neau,type="so")
mod18_neau<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=neau,type="so")
mod19_neau<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=neau,type="so")
mod20_neau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=neau,type="so")

neau_models<-list(mod1_neau,mod2_neau,mod3_neau,mod4_neau,mod5_neau,mod6_neau,mod7_neau,mod8_neau,mod9_neau,mod10_neau,mod11_neau,mod12_neau,mod13_neau,mod14_neau,mod15_neau,mod16_neau,mod17_neau,mod18_neau,mod19_neau,mod20_neau)
neau_results<-createAicTable(neau_models)
summary(neau_results)
capture.output(neau_results,file="mhi_neau.txt")

write.table((neau_results[["table"]]),file = "mhi_neau_AICTable.csv",sep = ",")

neau.psi.ma<-modAvg(aic.tab=neau_results,param="psi",index = 1:nrow(neau_results$table),conf = 0.95,predict = F,global_mhi)
neau.p.ma<-modAvg(aic.tab=neau_results,param="p",index = 1:nrow(neau_results$table),conf = 0.95,predict = F,global_mhi)

write.table(neau.psi.ma,file="mhi_neau_psi.csv",sep=",")
write.table(neau.p.ma,file="mhi_neau_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NEED")
getwd()

need_count<-read.csv("NEED_count.csv")

need_count<-data.frame(need_count,row.names = 1)

need<-createPao(data=need_count,unitcov=hab,survcov=obs)

is.pao(need)

names(need)
class(need)

need$unitcov
need$survcov

mod1_need<-occMod(model=list(psi~1,p~1),data=need,type="so")
mod2_need<-occMod(model=list(psi~Lat,p~1),data=need,type="so")
mod3_need<-occMod(model=list(psi~Long,p~1),data=need,type="so")
mod4_need<-occMod(model=list(psi~Lat+Long,p~1),data=need,type="so")
mod5_need<-occMod(model=list(psi~Hab,p~1),data=need,type="so")
mod6_need<-occMod(model=list(psi~Hab+Depth,p~1),data=need,type="so")
mod7_need<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=need,type="so")
mod8_need<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=need,type="so")
mod9_need<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=need,type="so")
mod10_need<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=need,type="so")
mod11_need<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=need,type="so")
mod12_need<-occMod(model=list(psi~1,p~Effort),data=need,type="so")
mod13_need<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=need,type="so")
mod14_need<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=need,type="so")
mod15_need<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=need,type="so")
mod16_need<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=need,type="so")
mod17_need<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=need,type="so")
mod18_need<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=need,type="so")
mod19_need<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=need,type="so")
mod20_need<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=need,type="so")

need_models<-list(mod1_need,mod2_need,mod3_need,mod4_need,mod5_need,mod6_need,mod7_need,mod8_need,mod9_need,mod10_need,mod11_need,mod12_need,mod13_need,mod14_need,mod15_need,mod16_need,mod17_need,mod18_need,mod19_need,mod20_need)
need_results<-createAicTable(need_models)
summary(need_results)
capture.output(need_results,file="mhi_need.txt")

write.table((need_results[["table"]]),file = "mhi_need_AICTable.csv",sep = ",")

need.psi.ma<-modAvg(aic.tab=need_results,param="psi",index = 1:nrow(need_results$table),conf = 0.95,predict = F,global_mhi)
need.p.ma<-modAvg(aic.tab=need_results,param="p",index = 1:nrow(need_results$table),conf = 0.95,predict = F,global_mhi)

write.table(need.psi.ma,file="mhi_need_psi.csv",sep=",")
write.table(need.p.ma,file="mhi_need_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NEMA")
getwd()

nema_count<-read.csv("NEMA_count.csv")

nema_count<-data.frame(nema_count,row.names = 1)

nema<-createPao(data=nema_count,unitcov=hab,survcov=obs)

is.pao(nema)

names(nema)
class(nema)

nema$unitcov
nema$survcov

mod1_nema<-occMod(model=list(psi~1,p~1),data=nema,type="so")
mod2_nema<-occMod(model=list(psi~Lat,p~1),data=nema,type="so")
mod3_nema<-occMod(model=list(psi~Long,p~1),data=nema,type="so")
mod4_nema<-occMod(model=list(psi~Lat+Long,p~1),data=nema,type="so")
mod5_nema<-occMod(model=list(psi~Hab,p~1),data=nema,type="so")
mod6_nema<-occMod(model=list(psi~Hab+Depth,p~1),data=nema,type="so")
mod7_nema<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=nema,type="so")
mod8_nema<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=nema,type="so")
mod9_nema<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=nema,type="so")
mod10_nema<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nema,type="so")
mod11_nema<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nema,type="so")
mod12_nema<-occMod(model=list(psi~1,p~Effort),data=nema,type="so")
mod13_nema<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nema,type="so")
mod14_nema<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=nema,type="so")
mod15_nema<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=nema,type="so")
mod16_nema<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nema,type="so")
mod17_nema<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=nema,type="so")
mod18_nema<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nema,type="so")
mod19_nema<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nema,type="so")
mod20_nema<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=nema,type="so")

nema_models<-list(mod1_nema,mod2_nema,mod3_nema,mod4_nema,mod5_nema,mod6_nema,mod7_nema,mod8_nema,mod9_nema,mod10_nema,mod11_nema,mod12_nema,mod13_nema,mod14_nema,mod15_nema,mod16_nema,mod17_nema,mod18_nema,mod19_nema,mod20_nema)
nema_results<-createAicTable(nema_models)
summary(nema_results)
capture.output(nema_results,file="mhi_nema.txt")

write.table((nema_results[["table"]]),file = "mhi_nema_AICTable.csv",sep = ",")

nema.psi.ma<-modAvg(aic.tab=nema_results,param="psi",index = 1:nrow(nema_results$table),conf = 0.95,predict = F,global_mhi)
nema.p.ma<-modAvg(aic.tab=nema_results,param="p",index = 1:nrow(nema_results$table),conf = 0.95,predict = F,global_mhi)

write.table(nema.psi.ma,file="mhi_nema_psi.csv",sep=",")
write.table(nema.p.ma,file="mhi_nema_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NESA")
getwd()

nesa_count<-read.csv("NESA_count.csv")

nesa_count<-data.frame(nesa_count,row.names = 1)

nesa<-createPao(data=nesa_count,unitcov=hab,survcov=obs)

is.pao(nesa)

names(nesa)
class(nesa)

nesa$unitcov
nesa$survcov

mod1_nesa<-occMod(model=list(psi~1,p~1),data=nesa,type="so")
mod2_nesa<-occMod(model=list(psi~Lat,p~1),data=nesa,type="so")
mod3_nesa<-occMod(model=list(psi~Long,p~1),data=nesa,type="so")
mod4_nesa<-occMod(model=list(psi~Lat+Long,p~1),data=nesa,type="so")
mod5_nesa<-occMod(model=list(psi~Hab,p~1),data=nesa,type="so")
mod6_nesa<-occMod(model=list(psi~Hab+Depth,p~1),data=nesa,type="so")
mod7_nesa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=nesa,type="so")
mod8_nesa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=nesa,type="so")
mod9_nesa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=nesa,type="so")
mod10_nesa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nesa,type="so")
mod11_nesa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nesa,type="so")
mod12_nesa<-occMod(model=list(psi~1,p~Effort),data=nesa,type="so")
mod13_nesa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nesa,type="so")
mod14_nesa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=nesa,type="so")
mod15_nesa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=nesa,type="so")
mod16_nesa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nesa,type="so")
mod17_nesa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=nesa,type="so")
mod18_nesa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nesa,type="so")
mod19_nesa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nesa,type="so")
mod20_nesa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=nesa,type="so")

nesa_models<-list(mod1_nesa,mod2_nesa,mod3_nesa,mod4_nesa,mod5_nesa,mod6_nesa,mod7_nesa,mod8_nesa,mod9_nesa,mod10_nesa,mod11_nesa,mod12_nesa,mod13_nesa,mod14_nesa,mod15_nesa,mod16_nesa,mod17_nesa,mod18_nesa,mod19_nesa,mod20_nesa)
nesa_results<-createAicTable(nesa_models)
summary(nesa_results)
capture.output(nesa_results,file="mhi_nesa.txt")

write.table((nesa_results[["table"]]),file = "mhi_nesa_AICTable.csv",sep = ",")

nesa.psi.ma<-modAvg(aic.tab=nesa_results,param="psi",index = 1:nrow(nesa_results$table),conf = 0.95,predict = F,global_mhi)
nesa.p.ma<-modAvg(aic.tab=nesa_results,param="p",index = 1:nrow(nesa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(nesa.psi.ma,file="mhi_nesa_psi.csv",sep=",")
write.table(nesa.p.ma,file="mhi_nesa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NESP")
getwd()

nesp_count<-read.csv("NESP_count.csv")

nesp_count<-data.frame(nesp_count,row.names = 1)

nesp<-createPao(data=nesp_count,unitcov=hab,survcov=obs)

is.pao(nesp)

names(nesp)
class(nesp)

nesp$unitcov
nesp$survcov

mod1_nesp<-occMod(model=list(psi~1,p~1),data=nesp,type="so")
mod2_nesp<-occMod(model=list(psi~Lat,p~1),data=nesp,type="so")
mod3_nesp<-occMod(model=list(psi~Long,p~1),data=nesp,type="so")
mod4_nesp<-occMod(model=list(psi~Lat+Long,p~1),data=nesp,type="so")
mod5_nesp<-occMod(model=list(psi~Hab,p~1),data=nesp,type="so")
mod6_nesp<-occMod(model=list(psi~Hab+Depth,p~1),data=nesp,type="so")
mod7_nesp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=nesp,type="so")
mod8_nesp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=nesp,type="so")
mod9_nesp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=nesp,type="so")
mod10_nesp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nesp,type="so")
mod11_nesp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nesp,type="so")
mod12_nesp<-occMod(model=list(psi~1,p~Effort),data=nesp,type="so")
mod13_nesp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nesp,type="so")
mod14_nesp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=nesp,type="so")
mod15_nesp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=nesp,type="so")
mod16_nesp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nesp,type="so")
mod17_nesp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=nesp,type="so")
mod18_nesp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nesp,type="so")
mod19_nesp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nesp,type="so")
mod20_nesp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=nesp,type="so")

nesp_models<-list(mod1_nesp,mod2_nesp,mod3_nesp,mod4_nesp,mod5_nesp,mod6_nesp,mod7_nesp,mod8_nesp,mod9_nesp,mod10_nesp,mod11_nesp,mod12_nesp,mod13_nesp,mod14_nesp,mod15_nesp,mod16_nesp,mod17_nesp,mod18_nesp,mod19_nesp,mod20_nesp)
nesp_results<-createAicTable(nesp_models)
summary(nesp_results)
capture.output(nesp_results,file="mhi_nesp.txt")

write.table((nesp_results[["table"]]),file = "mhi_nesp_AICTable.csv",sep = ",")

nesp.psi.ma<-modAvg(aic.tab=nesp_results,param="psi",index = 1:nrow(nesp_results$table),conf = 0.95,predict = F,global_mhi)
nesp.p.ma<-modAvg(aic.tab=nesp_results,param="p",index = 1:nrow(nesp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(nesp.psi.ma,file="mhi_nesp_psi.csv",sep=",")
write.table(nesp.p.ma,file="mhi_nesp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/NOTA")
getwd()

nota_count<-read.csv("NOTA_count.csv")

nota_count<-data.frame(nota_count,row.names = 1)

nota<-createPao(data=nota_count,unitcov=hab,survcov=obs)

is.pao(nota)

names(nota)
class(nota)

nota$unitcov
nota$survcov

mod1_nota<-occMod(model=list(psi~1,p~1),data=nota,type="so")
mod2_nota<-occMod(model=list(psi~Lat,p~1),data=nota,type="so")
mod3_nota<-occMod(model=list(psi~Long,p~1),data=nota,type="so")
mod4_nota<-occMod(model=list(psi~Lat+Long,p~1),data=nota,type="so")
mod5_nota<-occMod(model=list(psi~Hab,p~1),data=nota,type="so")
mod6_nota<-occMod(model=list(psi~Hab+Depth,p~1),data=nota,type="so")
mod7_nota<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=nota,type="so")
mod8_nota<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=nota,type="so")
mod9_nota<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=nota,type="so")
mod10_nota<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nota,type="so")
mod11_nota<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nota,type="so")
mod12_nota<-occMod(model=list(psi~1,p~Effort),data=nota,type="so")
mod13_nota<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nota,type="so")
mod14_nota<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=nota,type="so")
mod15_nota<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=nota,type="so")
mod16_nota<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=nota,type="so")
mod17_nota<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=nota,type="so")
mod18_nota<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=nota,type="so")
mod19_nota<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=nota,type="so")
mod20_nota<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=nota,type="so")

nota_models<-list(mod1_nota,mod2_nota,mod3_nota,mod4_nota,mod5_nota,mod6_nota,mod7_nota,mod8_nota,mod9_nota,mod10_nota,mod11_nota,mod12_nota,mod13_nota,mod14_nota,mod15_nota,mod16_nota,mod17_nota,mod18_nota,mod19_nota,mod20_nota)
nota_results<-createAicTable(nota_models)
summary(nota_results)
capture.output(nota_results,file="mhi_nota.txt")

write.table((nota_results[["table"]]),file = "mhi_nota_AICTable.csv",sep = ",")

nota.psi.ma<-modAvg(aic.tab=nota_results,param="psi",index = 1:nrow(nota_results$table),conf = 0.95,predict = F,global_mhi)
nota.p.ma<-modAvg(aic.tab=nota_results,param="p",index = 1:nrow(nota_results$table),conf = 0.95,predict = F,global_mhi)

write.table(nota.psi.ma,file="mhi_nota_psi.csv",sep=",")
write.table(nota.p.ma,file="mhi_nota_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/OPFA")
getwd()

opfa_count<-read.csv("OPFA_count.csv")

opfa_count<-data.frame(opfa_count,row.names = 1)

opfa<-createPao(data=opfa_count,unitcov=hab,survcov=obs)

is.pao(opfa)

names(opfa)
class(opfa)

opfa$unitcov
opfa$survcov

mod1_opfa<-occMod(model=list(psi~1,p~1),data=opfa,type="so")
mod2_opfa<-occMod(model=list(psi~Lat,p~1),data=opfa,type="so")
mod3_opfa<-occMod(model=list(psi~Long,p~1),data=opfa,type="so")
mod4_opfa<-occMod(model=list(psi~Lat+Long,p~1),data=opfa,type="so")
mod5_opfa<-occMod(model=list(psi~Hab,p~1),data=opfa,type="so")
mod6_opfa<-occMod(model=list(psi~Hab+Depth,p~1),data=opfa,type="so")
mod7_opfa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=opfa,type="so")
mod8_opfa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=opfa,type="so")
mod9_opfa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=opfa,type="so")
mod10_opfa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=opfa,type="so")
mod11_opfa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=opfa,type="so")
mod12_opfa<-occMod(model=list(psi~1,p~Effort),data=opfa,type="so")
mod13_opfa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=opfa,type="so")
mod14_opfa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=opfa,type="so")
mod15_opfa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=opfa,type="so")
mod16_opfa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=opfa,type="so")
mod17_opfa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=opfa,type="so")
mod18_opfa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=opfa,type="so")
mod19_opfa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=opfa,type="so")
mod20_opfa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=opfa,type="so")

opfa_models<-list(mod1_opfa,mod2_opfa,mod3_opfa,mod4_opfa,mod5_opfa,mod6_opfa,mod7_opfa,mod8_opfa,mod9_opfa,mod10_opfa,mod11_opfa,mod12_opfa,mod13_opfa,mod14_opfa,mod15_opfa,mod16_opfa,mod17_opfa,mod18_opfa,mod19_opfa,mod20_opfa)
opfa_results<-createAicTable(opfa_models)
summary(opfa_results)
capture.output(opfa_results,file="mhi_opfa.txt")

write.table((opfa_results[["table"]]),file = "mhi_opfa_AICTable.csv",sep = ",")

opfa.psi.ma<-modAvg(aic.tab=opfa_results,param="psi",index = 1:nrow(opfa_results$table),conf = 0.95,predict = F,global_mhi)
opfa.p.ma<-modAvg(aic.tab=opfa_results,param="p",index = 1:nrow(opfa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(opfa.psi.ma,file="mhi_opfa_psi.csv",sep=",")
write.table(opfa.p.ma,file="mhi_opfa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/OPPU")
getwd()

oppu_count<-read.csv("OPPU_count.csv")

oppu_count<-data.frame(oppu_count,row.names = 1)

oppu<-createPao(data=oppu_count,unitcov=hab,survcov=obs)

is.pao(oppu)

names(oppu)
class(oppu)

oppu$unitcov
oppu$survcov

mod1_oppu<-occMod(model=list(psi~1,p~1),data=oppu,type="so")
mod2_oppu<-occMod(model=list(psi~Lat,p~1),data=oppu,type="so")
mod3_oppu<-occMod(model=list(psi~Long,p~1),data=oppu,type="so")
mod4_oppu<-occMod(model=list(psi~Lat+Long,p~1),data=oppu,type="so")
mod5_oppu<-occMod(model=list(psi~Hab,p~1),data=oppu,type="so")
mod6_oppu<-occMod(model=list(psi~Hab+Depth,p~1),data=oppu,type="so")
mod7_oppu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=oppu,type="so")
mod8_oppu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=oppu,type="so")
mod9_oppu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=oppu,type="so")
mod10_oppu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oppu,type="so")
mod11_oppu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oppu,type="so")
mod12_oppu<-occMod(model=list(psi~1,p~Effort),data=oppu,type="so")
mod13_oppu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oppu,type="so")
mod14_oppu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=oppu,type="so")
mod15_oppu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=oppu,type="so")
mod16_oppu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oppu,type="so")
mod17_oppu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=oppu,type="so")
mod18_oppu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oppu,type="so")
mod19_oppu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oppu,type="so")
mod20_oppu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=oppu,type="so")

oppu_models<-list(mod1_oppu,mod2_oppu,mod3_oppu,mod4_oppu,mod5_oppu,mod6_oppu,mod7_oppu,mod8_oppu,mod9_oppu,mod10_oppu,mod11_oppu,mod12_oppu,mod13_oppu,mod14_oppu,mod15_oppu,mod16_oppu,mod17_oppu,mod18_oppu,mod19_oppu,mod20_oppu)
oppu_results<-createAicTable(oppu_models)
summary(oppu_results)
capture.output(oppu_results,file="mhi_oppu.txt")

write.table((oppu_results[["table"]]),file = "mhi_oppu_AICTable.csv",sep = ",")

oppu.psi.ma<-modAvg(aic.tab=oppu_results,param="psi",index = 1:nrow(oppu_results$table),conf = 0.95,predict = F,global_mhi)
oppu.p.ma<-modAvg(aic.tab=oppu_results,param="p",index = 1:nrow(oppu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(oppu.psi.ma,file="mhi_oppu_psi.csv",sep=",")
write.table(oppu.p.ma,file="mhi_oppu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/OSME")
getwd()

osme_count<-read.csv("OSME_count.csv")

osme_count<-data.frame(osme_count,row.names = 1)

osme<-createPao(data=osme_count,unitcov=hab,survcov=obs)

is.pao(osme)

names(osme)
class(osme)

osme$unitcov
osme$survcov

mod1_osme<-occMod(model=list(psi~1,p~1),data=osme,type="so")
mod2_osme<-occMod(model=list(psi~Lat,p~1),data=osme,type="so")
mod3_osme<-occMod(model=list(psi~Long,p~1),data=osme,type="so")
mod4_osme<-occMod(model=list(psi~Lat+Long,p~1),data=osme,type="so")
mod5_osme<-occMod(model=list(psi~Hab,p~1),data=osme,type="so")
mod6_osme<-occMod(model=list(psi~Hab+Depth,p~1),data=osme,type="so")
mod7_osme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=osme,type="so")
mod8_osme<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=osme,type="so")
mod9_osme<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=osme,type="so")
mod10_osme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=osme,type="so")
mod11_osme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=osme,type="so")
mod12_osme<-occMod(model=list(psi~1,p~Effort),data=osme,type="so")
mod13_osme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=osme,type="so")
mod14_osme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=osme,type="so")
mod15_osme<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=osme,type="so")
mod16_osme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=osme,type="so")
mod17_osme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=osme,type="so")
mod18_osme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=osme,type="so")
mod19_osme<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=osme,type="so")
mod20_osme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=osme,type="so")

osme_models<-list(mod1_osme,mod2_osme,mod3_osme,mod4_osme,mod5_osme,mod6_osme,mod7_osme,mod8_osme,mod9_osme,mod10_osme,mod11_osme,mod12_osme,mod13_osme,mod14_osme,mod15_osme,mod16_osme,mod17_osme,mod18_osme,mod19_osme,mod20_osme)
osme_results<-createAicTable(osme_models)
summary(osme_results)
capture.output(osme_results,file="mhi_osme.txt")

write.table((osme_results[["table"]]),file = "mhi_osme_AICTable.csv",sep = ",")

osme.psi.ma<-modAvg(aic.tab=osme_results,param="psi",index = 1:nrow(osme_results$table),conf = 0.95,predict = F,global_mhi)
osme.p.ma<-modAvg(aic.tab=osme_results,param="p",index = 1:nrow(osme_results$table),conf = 0.95,predict = F,global_mhi)

write.table(osme.psi.ma,file="mhi_osme_psi.csv",sep=",")
write.table(osme.p.ma,file="mhi_osme_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/OSWH")
getwd()

oswh_count<-read.csv("OSWH_count.csv")

oswh_count<-data.frame(oswh_count,row.names = 1)

oswh<-createPao(data=oswh_count,unitcov=hab,survcov=obs)

is.pao(oswh)

names(oswh)
class(oswh)

oswh$unitcov
oswh$survcov

mod1_oswh<-occMod(model=list(psi~1,p~1),data=oswh,type="so")
mod2_oswh<-occMod(model=list(psi~Lat,p~1),data=oswh,type="so")
mod3_oswh<-occMod(model=list(psi~Long,p~1),data=oswh,type="so")
mod4_oswh<-occMod(model=list(psi~Lat+Long,p~1),data=oswh,type="so")
mod5_oswh<-occMod(model=list(psi~Hab,p~1),data=oswh,type="so")
mod6_oswh<-occMod(model=list(psi~Hab+Depth,p~1),data=oswh,type="so")
mod7_oswh<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=oswh,type="so")
mod8_oswh<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=oswh,type="so")
mod9_oswh<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=oswh,type="so")
mod10_oswh<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oswh,type="so")
mod11_oswh<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oswh,type="so")
mod12_oswh<-occMod(model=list(psi~1,p~Effort),data=oswh,type="so")
mod13_oswh<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oswh,type="so")
mod14_oswh<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=oswh,type="so")
mod15_oswh<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=oswh,type="so")
mod16_oswh<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oswh,type="so")
mod17_oswh<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=oswh,type="so")
mod18_oswh<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oswh,type="so")
mod19_oswh<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oswh,type="so")
mod20_oswh<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=oswh,type="so")

oswh_models<-list(mod1_oswh,mod2_oswh,mod3_oswh,mod4_oswh,mod5_oswh,mod6_oswh,mod7_oswh,mod8_oswh,mod9_oswh,mod10_oswh,mod11_oswh,mod12_oswh,mod13_oswh,mod14_oswh,mod15_oswh,mod16_oswh,mod17_oswh,mod18_oswh,mod19_oswh,mod20_oswh)
oswh_results<-createAicTable(oswh_models)
summary(oswh_results)
capture.output(oswh_results,file="mhi_oswh.txt")

write.table((oswh_results[["table"]]),file = "mhi_oswh_AICTable.csv",sep = ",")

oswh.psi.ma<-modAvg(aic.tab=oswh_results,param="psi",index = 1:nrow(oswh_results$table),conf = 0.95,predict = F,global_mhi)
oswh.p.ma<-modAvg(aic.tab=oswh_results,param="p",index = 1:nrow(oswh_results$table),conf = 0.95,predict = F,global_mhi)

write.table(oswh.psi.ma,file="mhi_oswh_psi.csv",sep=",")
write.table(oswh.p.ma,file="mhi_oswh_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/OXBI")
getwd()

oxbi_count<-read.csv("OXBI_count.csv")

oxbi_count<-data.frame(oxbi_count,row.names = 1)

oxbi<-createPao(data=oxbi_count,unitcov=hab,survcov=obs)

is.pao(oxbi)

names(oxbi)
class(oxbi)

oxbi$unitcov
oxbi$survcov

mod1_oxbi<-occMod(model=list(psi~1,p~1),data=oxbi,type="so")
mod2_oxbi<-occMod(model=list(psi~Lat,p~1),data=oxbi,type="so")
mod3_oxbi<-occMod(model=list(psi~Long,p~1),data=oxbi,type="so")
mod4_oxbi<-occMod(model=list(psi~Lat+Long,p~1),data=oxbi,type="so")
mod5_oxbi<-occMod(model=list(psi~Hab,p~1),data=oxbi,type="so")
mod6_oxbi<-occMod(model=list(psi~Hab+Depth,p~1),data=oxbi,type="so")
mod7_oxbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=oxbi,type="so")
mod8_oxbi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=oxbi,type="so")
mod9_oxbi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=oxbi,type="so")
mod10_oxbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oxbi,type="so")
mod11_oxbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oxbi,type="so")
mod12_oxbi<-occMod(model=list(psi~1,p~Effort),data=oxbi,type="so")
mod13_oxbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oxbi,type="so")
mod14_oxbi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=oxbi,type="so")
mod15_oxbi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=oxbi,type="so")
mod16_oxbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oxbi,type="so")
mod17_oxbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=oxbi,type="so")
mod18_oxbi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oxbi,type="so")
mod19_oxbi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oxbi,type="so")
mod20_oxbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=oxbi,type="so")

oxbi_models<-list(mod1_oxbi,mod2_oxbi,mod3_oxbi,mod4_oxbi,mod5_oxbi,mod6_oxbi,mod7_oxbi,mod8_oxbi,mod9_oxbi,mod10_oxbi,mod11_oxbi,mod12_oxbi,mod13_oxbi,mod14_oxbi,mod15_oxbi,mod16_oxbi,mod17_oxbi,mod18_oxbi,mod19_oxbi,mod20_oxbi)
oxbi_results<-createAicTable(oxbi_models)
summary(oxbi_results)
capture.output(oxbi_results,file="mhi_oxbi.txt")

write.table((oxbi_results[["table"]]),file = "mhi_oxbi_AICTable.csv",sep = ",")

oxbi.psi.ma<-modAvg(aic.tab=oxbi_results,param="psi",index = 1:nrow(oxbi_results$table),conf = 0.95,predict = F,global_mhi)
oxbi.p.ma<-modAvg(aic.tab=oxbi_results,param="p",index = 1:nrow(oxbi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(oxbi.psi.ma,file="mhi_oxbi_psi.csv",sep=",")
write.table(oxbi.p.ma,file="mhi_oxbi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/OXTY")
getwd()

oxty_count<-read.csv("OXTY_count.csv")

oxty_count<-data.frame(oxty_count,row.names = 1)

oxty<-createPao(data=oxty_count,unitcov=hab,survcov=obs)

is.pao(oxty)

names(oxty)
class(oxty)

oxty$unitcov
oxty$survcov

mod1_oxty<-occMod(model=list(psi~1,p~1),data=oxty,type="so")
mod2_oxty<-occMod(model=list(psi~Lat,p~1),data=oxty,type="so")
mod3_oxty<-occMod(model=list(psi~Long,p~1),data=oxty,type="so")
mod4_oxty<-occMod(model=list(psi~Lat+Long,p~1),data=oxty,type="so")
mod5_oxty<-occMod(model=list(psi~Hab,p~1),data=oxty,type="so")
mod6_oxty<-occMod(model=list(psi~Hab+Depth,p~1),data=oxty,type="so")
mod7_oxty<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=oxty,type="so")
mod8_oxty<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=oxty,type="so")
mod9_oxty<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=oxty,type="so")
mod10_oxty<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oxty,type="so")
mod11_oxty<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oxty,type="so")
mod12_oxty<-occMod(model=list(psi~1,p~Effort),data=oxty,type="so")
mod13_oxty<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oxty,type="so")
mod14_oxty<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=oxty,type="so")
mod15_oxty<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=oxty,type="so")
mod16_oxty<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oxty,type="so")
mod17_oxty<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=oxty,type="so")
mod18_oxty<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oxty,type="so")
mod19_oxty<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oxty,type="so")
mod20_oxty<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=oxty,type="so")

oxty_models<-list(mod1_oxty,mod2_oxty,mod3_oxty,mod4_oxty,mod5_oxty,mod6_oxty,mod7_oxty,mod8_oxty,mod9_oxty,mod10_oxty,mod11_oxty,mod12_oxty,mod13_oxty,mod14_oxty,mod15_oxty,mod16_oxty,mod17_oxty,mod18_oxty,mod19_oxty,mod20_oxty)
oxty_results<-createAicTable(oxty_models)
summary(oxty_results)
capture.output(oxty_results,file="mhi_oxty.txt")

write.table((oxty_results[["table"]]),file = "mhi_oxty_AICTable.csv",sep = ",")

oxty.psi.ma<-modAvg(aic.tab=oxty_results,param="psi",index = 1:nrow(oxty_results$table),conf = 0.95,predict = F,global_mhi)
oxty.p.ma<-modAvg(aic.tab=oxty_results,param="p",index = 1:nrow(oxty_results$table),conf = 0.95,predict = F,global_mhi)

write.table(oxty.psi.ma,file="mhi_oxty_psi.csv",sep=",")
write.table(oxty.p.ma,file="mhi_oxty_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/OXUN")
getwd()

oxun_count<-read.csv("OXUN_count.csv")

oxun_count<-data.frame(oxun_count,row.names = 1)

oxun<-createPao(data=oxun_count,unitcov=hab,survcov=obs)

is.pao(oxun)

names(oxun)
class(oxun)

oxun$unitcov
oxun$survcov

mod1_oxun<-occMod(model=list(psi~1,p~1),data=oxun,type="so")
mod2_oxun<-occMod(model=list(psi~Lat,p~1),data=oxun,type="so")
mod3_oxun<-occMod(model=list(psi~Long,p~1),data=oxun,type="so")
mod4_oxun<-occMod(model=list(psi~Lat+Long,p~1),data=oxun,type="so")
mod5_oxun<-occMod(model=list(psi~Hab,p~1),data=oxun,type="so")
mod6_oxun<-occMod(model=list(psi~Hab+Depth,p~1),data=oxun,type="so")
mod7_oxun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=oxun,type="so")
mod8_oxun<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=oxun,type="so")
mod9_oxun<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=oxun,type="so")
mod10_oxun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oxun,type="so")
mod11_oxun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oxun,type="so")
mod12_oxun<-occMod(model=list(psi~1,p~Effort),data=oxun,type="so")
mod13_oxun<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oxun,type="so")
mod14_oxun<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=oxun,type="so")
mod15_oxun<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=oxun,type="so")
mod16_oxun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=oxun,type="so")
mod17_oxun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=oxun,type="so")
mod18_oxun<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=oxun,type="so")
mod19_oxun<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=oxun,type="so")
mod20_oxun<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=oxun,type="so")

oxun_models<-list(mod1_oxun,mod2_oxun,mod3_oxun,mod4_oxun,mod5_oxun,mod6_oxun,mod7_oxun,mod8_oxun,mod9_oxun,mod10_oxun,mod11_oxun,mod12_oxun,mod13_oxun,mod14_oxun,mod15_oxun,mod16_oxun,mod17_oxun,mod18_oxun,mod19_oxun,mod20_oxun)
oxun_results<-createAicTable(oxun_models)
summary(oxun_results)
capture.output(oxun_results,file="mhi_oxun.txt")

write.table((oxun_results[["table"]]),file = "mhi_oxun_AICTable.csv",sep = ",")

oxun.psi.ma<-modAvg(aic.tab=oxun_results,param="psi",index = 1:nrow(oxun_results$table),conf = 0.95,predict = F,global_mhi)
oxun.p.ma<-modAvg(aic.tab=oxun_results,param="p",index = 1:nrow(oxun_results$table),conf = 0.95,predict = F,global_mhi)

write.table(oxun.psi.ma,file="mhi_oxun_psi.csv",sep=",")
write.table(oxun.p.ma,file="mhi_oxun_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PAAR")
getwd()

paar_count<-read.csv("PAAR_count.csv")

paar_count<-data.frame(paar_count,row.names = 1)

paar<-createPao(data=paar_count,unitcov=hab,survcov=obs)

is.pao(paar)

names(paar)
class(paar)

paar$unitcov
paar$survcov

mod1_paar<-occMod(model=list(psi~1,p~1),data=paar,type="so")
mod2_paar<-occMod(model=list(psi~Lat,p~1),data=paar,type="so")
mod3_paar<-occMod(model=list(psi~Long,p~1),data=paar,type="so")
mod4_paar<-occMod(model=list(psi~Lat+Long,p~1),data=paar,type="so")
mod5_paar<-occMod(model=list(psi~Hab,p~1),data=paar,type="so")
mod6_paar<-occMod(model=list(psi~Hab+Depth,p~1),data=paar,type="so")
mod7_paar<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=paar,type="so")
mod8_paar<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=paar,type="so")
mod9_paar<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=paar,type="so")
mod10_paar<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=paar,type="so")
mod11_paar<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=paar,type="so")
mod12_paar<-occMod(model=list(psi~1,p~Effort),data=paar,type="so")
mod13_paar<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=paar,type="so")
mod14_paar<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=paar,type="so")
mod15_paar<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=paar,type="so")
mod16_paar<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=paar,type="so")
mod17_paar<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=paar,type="so")
mod18_paar<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=paar,type="so")
mod19_paar<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=paar,type="so")
mod20_paar<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=paar,type="so")

paar_models<-list(mod1_paar,mod2_paar,mod3_paar,mod4_paar,mod5_paar,mod6_paar,mod7_paar,mod8_paar,mod9_paar,mod10_paar,mod11_paar,mod12_paar,mod13_paar,mod14_paar,mod15_paar,mod16_paar,mod17_paar,mod18_paar,mod19_paar,mod20_paar)
paar_results<-createAicTable(paar_models)
summary(paar_results)
capture.output(paar_results,file="mhi_paar.txt")

write.table((paar_results[["table"]]),file = "mhi_paar_AICTable.csv",sep = ",")

paar.psi.ma<-modAvg(aic.tab=paar_results,param="psi",index = 1:nrow(paar_results$table),conf = 0.95,predict = F,global_mhi)
paar.p.ma<-modAvg(aic.tab=paar_results,param="p",index = 1:nrow(paar_results$table),conf = 0.95,predict = F,global_mhi)

write.table(paar.psi.ma,file="mhi_paar_psi.csv",sep=",")
write.table(paar.p.ma,file="mhi_paar_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PACY")
getwd()

pacy_count<-read.csv("PACY_count.csv")

pacy_count<-data.frame(pacy_count,row.names = 1)

pacy<-createPao(data=pacy_count,unitcov=hab,survcov=obs)

is.pao(pacy)

names(pacy)
class(pacy)

pacy$unitcov
pacy$survcov

mod1_pacy<-occMod(model=list(psi~1,p~1),data=pacy,type="so")
mod2_pacy<-occMod(model=list(psi~Lat,p~1),data=pacy,type="so")
mod3_pacy<-occMod(model=list(psi~Long,p~1),data=pacy,type="so")
mod4_pacy<-occMod(model=list(psi~Lat+Long,p~1),data=pacy,type="so")
mod5_pacy<-occMod(model=list(psi~Hab,p~1),data=pacy,type="so")
mod6_pacy<-occMod(model=list(psi~Hab+Depth,p~1),data=pacy,type="so")
mod7_pacy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pacy,type="so")
mod8_pacy<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pacy,type="so")
mod9_pacy<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pacy,type="so")
mod10_pacy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pacy,type="so")
mod11_pacy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pacy,type="so")
mod12_pacy<-occMod(model=list(psi~1,p~Effort),data=pacy,type="so")
mod13_pacy<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pacy,type="so")
mod14_pacy<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pacy,type="so")
mod15_pacy<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pacy,type="so")
mod16_pacy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pacy,type="so")
mod17_pacy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pacy,type="so")
mod18_pacy<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pacy,type="so")
mod19_pacy<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pacy,type="so")
mod20_pacy<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pacy,type="so")

pacy_models<-list(mod1_pacy,mod2_pacy,mod3_pacy,mod4_pacy,mod5_pacy,mod6_pacy,mod7_pacy,mod8_pacy,mod9_pacy,mod10_pacy,mod11_pacy,mod12_pacy,mod13_pacy,mod14_pacy,mod15_pacy,mod16_pacy,mod17_pacy,mod18_pacy,mod19_pacy,mod20_pacy)
pacy_results<-createAicTable(pacy_models)
summary(pacy_results)
capture.output(pacy_results,file="mhi_pacy.txt")

write.table((pacy_results[["table"]]),file = "mhi_pacy_AICTable.csv",sep = ",")

pacy.psi.ma<-modAvg(aic.tab=pacy_results,param="psi",index = 1:nrow(pacy_results$table),conf = 0.95,predict = F,global_mhi)
pacy.p.ma<-modAvg(aic.tab=pacy_results,param="p",index = 1:nrow(pacy_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pacy.psi.ma,file="mhi_pacy_psi.csv",sep=",")
write.table(pacy.p.ma,file="mhi_pacy_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PAFO")
getwd()

pafo_count<-read.csv("PAFO_count.csv")

pafo_count<-data.frame(pafo_count,row.names = 1)

pafo<-createPao(data=pafo_count,unitcov=hab,survcov=obs)

is.pao(pafo)

names(pafo)
class(pafo)

pafo$unitcov
pafo$survcov

mod1_pafo<-occMod(model=list(psi~1,p~1),data=pafo,type="so")
mod2_pafo<-occMod(model=list(psi~Lat,p~1),data=pafo,type="so")
mod3_pafo<-occMod(model=list(psi~Long,p~1),data=pafo,type="so")
mod4_pafo<-occMod(model=list(psi~Lat+Long,p~1),data=pafo,type="so")
mod5_pafo<-occMod(model=list(psi~Hab,p~1),data=pafo,type="so")
mod6_pafo<-occMod(model=list(psi~Hab+Depth,p~1),data=pafo,type="so")
mod7_pafo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pafo,type="so")
mod8_pafo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pafo,type="so")
mod9_pafo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pafo,type="so")
mod10_pafo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pafo,type="so")
mod11_pafo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pafo,type="so")
mod12_pafo<-occMod(model=list(psi~1,p~Effort),data=pafo,type="so")
mod13_pafo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pafo,type="so")
mod14_pafo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pafo,type="so")
mod15_pafo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pafo,type="so")
mod16_pafo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pafo,type="so")
mod17_pafo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pafo,type="so")
mod18_pafo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pafo,type="so")
mod19_pafo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pafo,type="so")
mod20_pafo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pafo,type="so")

pafo_models<-list(mod1_pafo,mod2_pafo,mod3_pafo,mod4_pafo,mod5_pafo,mod6_pafo,mod7_pafo,mod8_pafo,mod9_pafo,mod10_pafo,mod11_pafo,mod12_pafo,mod13_pafo,mod14_pafo,mod15_pafo,mod16_pafo,mod17_pafo,mod18_pafo,mod19_pafo,mod20_pafo)
pafo_results<-createAicTable(pafo_models)
summary(pafo_results)
capture.output(pafo_results,file="mhi_pafo.txt")

write.table((pafo_results[["table"]]),file = "mhi_pafo_AICTable.csv",sep = ",")

pafo.psi.ma<-modAvg(aic.tab=pafo_results,param="psi",index = 1:nrow(pafo_results$table),conf = 0.95,predict = F,global_mhi)
pafo.p.ma<-modAvg(aic.tab=pafo_results,param="p",index = 1:nrow(pafo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pafo.psi.ma,file="mhi_pafo_psi.csv",sep=",")
write.table(pafo.p.ma,file="mhi_pafo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PAIN")
getwd()

pain_count<-read.csv("PAIN_count.csv")

pain_count<-data.frame(pain_count,row.names = 1)

pain<-createPao(data=pain_count,unitcov=hab,survcov=obs)

is.pao(pain)

names(pain)
class(pain)

pain$unitcov
pain$survcov

mod1_pain<-occMod(model=list(psi~1,p~1),data=pain,type="so")
mod2_pain<-occMod(model=list(psi~Lat,p~1),data=pain,type="so")
mod3_pain<-occMod(model=list(psi~Long,p~1),data=pain,type="so")
mod4_pain<-occMod(model=list(psi~Lat+Long,p~1),data=pain,type="so")
mod5_pain<-occMod(model=list(psi~Hab,p~1),data=pain,type="so")
mod6_pain<-occMod(model=list(psi~Hab+Depth,p~1),data=pain,type="so")
mod7_pain<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pain,type="so")
mod8_pain<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pain,type="so")
mod9_pain<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pain,type="so")
mod10_pain<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pain,type="so")
mod11_pain<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pain,type="so")
mod12_pain<-occMod(model=list(psi~1,p~Effort),data=pain,type="so")
mod13_pain<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pain,type="so")
mod14_pain<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pain,type="so")
mod15_pain<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pain,type="so")
mod16_pain<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pain,type="so")
mod17_pain<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pain,type="so")
mod18_pain<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pain,type="so")
mod19_pain<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pain,type="so")
mod20_pain<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pain,type="so")

pain_models<-list(mod1_pain,mod2_pain,mod3_pain,mod4_pain,mod5_pain,mod6_pain,mod7_pain,mod8_pain,mod9_pain,mod10_pain,mod11_pain,mod12_pain,mod13_pain,mod14_pain,mod15_pain,mod16_pain,mod17_pain,mod18_pain,mod19_pain,mod20_pain)
pain_results<-createAicTable(pain_models)
summary(pain_results)
capture.output(pain_results,file="mhi_pain.txt")

write.table((pain_results[["table"]]),file = "mhi_pain_AICTable.csv",sep = ",")

pain.psi.ma<-modAvg(aic.tab=pain_results,param="psi",index = 1:nrow(pain_results$table),conf = 0.95,predict = F,global_mhi)
pain.p.ma<-modAvg(aic.tab=pain_results,param="p",index = 1:nrow(pain_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pain.psi.ma,file="mhi_pain_psi.csv",sep=",")
write.table(pain.p.ma,file="mhi_pain_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PAMU")
getwd()

pamu_count<-read.csv("PAMU_count.csv")

pamu_count<-data.frame(pamu_count,row.names = 1)

pamu<-createPao(data=pamu_count,unitcov=hab,survcov=obs)

is.pao(pamu)

names(pamu)
class(pamu)

pamu$unitcov
pamu$survcov

mod1_pamu<-occMod(model=list(psi~1,p~1),data=pamu,type="so")
mod2_pamu<-occMod(model=list(psi~Lat,p~1),data=pamu,type="so")
mod3_pamu<-occMod(model=list(psi~Long,p~1),data=pamu,type="so")
mod4_pamu<-occMod(model=list(psi~Lat+Long,p~1),data=pamu,type="so")
mod5_pamu<-occMod(model=list(psi~Hab,p~1),data=pamu,type="so")
mod6_pamu<-occMod(model=list(psi~Hab+Depth,p~1),data=pamu,type="so")
mod7_pamu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pamu,type="so")
mod8_pamu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pamu,type="so")
mod9_pamu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pamu,type="so")
mod10_pamu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pamu,type="so")
mod11_pamu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pamu,type="so")
mod12_pamu<-occMod(model=list(psi~1,p~Effort),data=pamu,type="so")
mod13_pamu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pamu,type="so")
mod14_pamu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pamu,type="so")
mod15_pamu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pamu,type="so")
mod16_pamu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pamu,type="so")
mod17_pamu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pamu,type="so")
mod18_pamu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pamu,type="so")
mod19_pamu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pamu,type="so")
mod20_pamu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pamu,type="so")

pamu_models<-list(mod1_pamu,mod2_pamu,mod3_pamu,mod4_pamu,mod5_pamu,mod6_pamu,mod7_pamu,mod8_pamu,mod9_pamu,mod10_pamu,mod11_pamu,mod12_pamu,mod13_pamu,mod14_pamu,mod15_pamu,mod16_pamu,mod17_pamu,mod18_pamu,mod19_pamu,mod20_pamu)
pamu_results<-createAicTable(pamu_models)
summary(pamu_results)
capture.output(pamu_results,file="mhi_pamu.txt")

write.table((pamu_results[["table"]]),file = "mhi_pamu_AICTable.csv",sep = ",")

pamu.psi.ma<-modAvg(aic.tab=pamu_results,param="psi",index = 1:nrow(pamu_results$table),conf = 0.95,predict = F,global_mhi)
pamu.p.ma<-modAvg(aic.tab=pamu_results,param="p",index = 1:nrow(pamu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pamu.psi.ma,file="mhi_pamu_psi.csv",sep=",")
write.table(pamu.p.ma,file="mhi_pamu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PAPL")
getwd()

papl_count<-read.csv("PAPL_count.csv")

papl_count<-data.frame(papl_count,row.names = 1)

papl<-createPao(data=papl_count,unitcov=hab,survcov=obs)

is.pao(papl)

names(papl)
class(papl)

papl$unitcov
papl$survcov

mod1_papl<-occMod(model=list(psi~1,p~1),data=papl,type="so")
mod2_papl<-occMod(model=list(psi~Lat,p~1),data=papl,type="so")
mod3_papl<-occMod(model=list(psi~Long,p~1),data=papl,type="so")
mod4_papl<-occMod(model=list(psi~Lat+Long,p~1),data=papl,type="so")
mod5_papl<-occMod(model=list(psi~Hab,p~1),data=papl,type="so")
mod6_papl<-occMod(model=list(psi~Hab+Depth,p~1),data=papl,type="so")
mod7_papl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=papl,type="so")
mod8_papl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=papl,type="so")
mod9_papl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=papl,type="so")
mod10_papl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=papl,type="so")
mod11_papl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=papl,type="so")
mod12_papl<-occMod(model=list(psi~1,p~Effort),data=papl,type="so")
mod13_papl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=papl,type="so")
mod14_papl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=papl,type="so")
mod15_papl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=papl,type="so")
mod16_papl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=papl,type="so")
mod17_papl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=papl,type="so")
mod18_papl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=papl,type="so")
mod19_papl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=papl,type="so")
mod20_papl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=papl,type="so")

papl_models<-list(mod1_papl,mod2_papl,mod3_papl,mod4_papl,mod5_papl,mod6_papl,mod7_papl,mod8_papl,mod9_papl,mod10_papl,mod11_papl,mod12_papl,mod13_papl,mod14_papl,mod15_papl,mod16_papl,mod17_papl,mod18_papl,mod19_papl,mod20_papl)
papl_results<-createAicTable(papl_models)
summary(papl_results)
capture.output(papl_results,file="mhi_papl.txt")

write.table((papl_results[["table"]]),file = "mhi_papl_AICTable.csv",sep = ",")

papl.psi.ma<-modAvg(aic.tab=papl_results,param="psi",index = 1:nrow(papl_results$table),conf = 0.95,predict = F,global_mhi)
papl.p.ma<-modAvg(aic.tab=papl_results,param="p",index = 1:nrow(papl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(papl.psi.ma,file="mhi_papl_psi.csv",sep=",")
write.table(papl.p.ma,file="mhi_papl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PAPO")
getwd()

papo_count<-read.csv("PAPO_count.csv")

papo_count<-data.frame(papo_count,row.names = 1)

papo<-createPao(data=papo_count,unitcov=hab,survcov=obs)

is.pao(papo)

names(papo)
class(papo)

papo$unitcov
papo$survcov

mod1_papo<-occMod(model=list(psi~1,p~1),data=papo,type="so")
mod2_papo<-occMod(model=list(psi~Lat,p~1),data=papo,type="so")
mod3_papo<-occMod(model=list(psi~Long,p~1),data=papo,type="so")
mod4_papo<-occMod(model=list(psi~Lat+Long,p~1),data=papo,type="so")
mod5_papo<-occMod(model=list(psi~Hab,p~1),data=papo,type="so")
mod6_papo<-occMod(model=list(psi~Hab+Depth,p~1),data=papo,type="so")
mod7_papo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=papo,type="so")
mod8_papo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=papo,type="so")
mod9_papo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=papo,type="so")
mod10_papo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=papo,type="so")
mod11_papo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=papo,type="so")
mod12_papo<-occMod(model=list(psi~1,p~Effort),data=papo,type="so")
mod13_papo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=papo,type="so")
mod14_papo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=papo,type="so")
mod15_papo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=papo,type="so")
mod16_papo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=papo,type="so")
mod17_papo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=papo,type="so")
mod18_papo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=papo,type="so")
mod19_papo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=papo,type="so")
mod20_papo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=papo,type="so")

papo_models<-list(mod1_papo,mod2_papo,mod3_papo,mod4_papo,mod5_papo,mod6_papo,mod7_papo,mod8_papo,mod9_papo,mod10_papo,mod11_papo,mod12_papo,mod13_papo,mod14_papo,mod15_papo,mod16_papo,mod17_papo,mod18_papo,mod19_papo,mod20_papo)
papo_results<-createAicTable(papo_models)
summary(papo_results)
capture.output(papo_results,file="mhi_papo.txt")

write.table((papo_results[["table"]]),file = "mhi_papo_AICTable.csv",sep = ",")

papo.psi.ma<-modAvg(aic.tab=papo_results,param="psi",index = 1:nrow(papo_results$table),conf = 0.95,predict = F,global_mhi)
papo.p.ma<-modAvg(aic.tab=papo_results,param="p",index = 1:nrow(papo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(papo.psi.ma,file="mhi_papo_psi.csv",sep=",")
write.table(papo.p.ma,file="mhi_papo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PARR")
getwd()

parr_count<-read.csv("PARR_count.csv")

parr_count<-data.frame(parr_count,row.names = 1)

parr<-createPao(data=parr_count,unitcov=hab,survcov=obs)

is.pao(parr)

names(parr)
class(parr)

parr$unitcov
parr$survcov

mod1_parr<-occMod(model=list(psi~1,p~1),data=parr,type="so")
mod2_parr<-occMod(model=list(psi~Lat,p~1),data=parr,type="so")
mod3_parr<-occMod(model=list(psi~Long,p~1),data=parr,type="so")
mod4_parr<-occMod(model=list(psi~Lat+Long,p~1),data=parr,type="so")
mod5_parr<-occMod(model=list(psi~Hab,p~1),data=parr,type="so")
mod6_parr<-occMod(model=list(psi~Hab+Depth,p~1),data=parr,type="so")
mod7_parr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=parr,type="so")
mod8_parr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=parr,type="so")
mod9_parr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=parr,type="so")
mod10_parr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=parr,type="so")
mod11_parr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=parr,type="so")
mod12_parr<-occMod(model=list(psi~1,p~Effort),data=parr,type="so")
mod13_parr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=parr,type="so")
mod14_parr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=parr,type="so")
mod15_parr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=parr,type="so")
mod16_parr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=parr,type="so")
mod17_parr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=parr,type="so")
mod18_parr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=parr,type="so")
mod19_parr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=parr,type="so")
mod20_parr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=parr,type="so")

parr_models<-list(mod1_parr,mod2_parr,mod3_parr,mod4_parr,mod5_parr,mod6_parr,mod7_parr,mod8_parr,mod9_parr,mod10_parr,mod11_parr,mod12_parr,mod13_parr,mod14_parr,mod15_parr,mod16_parr,mod17_parr,mod18_parr,mod19_parr,mod20_parr)
parr_results<-createAicTable(parr_models)
summary(parr_results)
capture.output(parr_results,file="mhi_parr.txt")

write.table((parr_results[["table"]]),file = "mhi_parr_AICTable.csv",sep = ",")

parr.psi.ma<-modAvg(aic.tab=parr_results,param="psi",index = 1:nrow(parr_results$table),conf = 0.95,predict = F,global_mhi)
parr.p.ma<-modAvg(aic.tab=parr_results,param="p",index = 1:nrow(parr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(parr.psi.ma,file="mhi_parr_psi.csv",sep=",")
write.table(parr.p.ma,file="mhi_parr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PASC")
getwd()

pasc_count<-read.csv("PASC_count.csv")

pasc_count<-data.frame(pasc_count,row.names = 1)

pasc<-createPao(data=pasc_count,unitcov=hab,survcov=obs)

is.pao(pasc)

names(pasc)
class(pasc)

pasc$unitcov
pasc$survcov

mod1_pasc<-occMod(model=list(psi~1,p~1),data=pasc,type="so")
mod2_pasc<-occMod(model=list(psi~Lat,p~1),data=pasc,type="so")
mod3_pasc<-occMod(model=list(psi~Long,p~1),data=pasc,type="so")
mod4_pasc<-occMod(model=list(psi~Lat+Long,p~1),data=pasc,type="so")
mod5_pasc<-occMod(model=list(psi~Hab,p~1),data=pasc,type="so")
mod6_pasc<-occMod(model=list(psi~Hab+Depth,p~1),data=pasc,type="so")
mod7_pasc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pasc,type="so")
mod8_pasc<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pasc,type="so")
mod9_pasc<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pasc,type="so")
mod10_pasc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pasc,type="so")
mod11_pasc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pasc,type="so")
mod12_pasc<-occMod(model=list(psi~1,p~Effort),data=pasc,type="so")
mod13_pasc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pasc,type="so")
mod14_pasc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pasc,type="so")
mod15_pasc<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pasc,type="so")
mod16_pasc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pasc,type="so")
mod17_pasc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pasc,type="so")
mod18_pasc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pasc,type="so")
mod19_pasc<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pasc,type="so")
mod20_pasc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pasc,type="so")

pasc_models<-list(mod1_pasc,mod2_pasc,mod3_pasc,mod4_pasc,mod5_pasc,mod6_pasc,mod7_pasc,mod8_pasc,mod9_pasc,mod10_pasc,mod11_pasc,mod12_pasc,mod13_pasc,mod14_pasc,mod15_pasc,mod16_pasc,mod17_pasc,mod18_pasc,mod19_pasc,mod20_pasc)
pasc_results<-createAicTable(pasc_models)
summary(pasc_results)
capture.output(pasc_results,file="mhi_pasc.txt")

write.table((pasc_results[["table"]]),file = "mhi_pasc_AICTable.csv",sep = ",")

pasc.psi.ma<-modAvg(aic.tab=pasc_results,param="psi",index = 1:nrow(pasc_results$table),conf = 0.95,predict = F,global_mhi)
pasc.p.ma<-modAvg(aic.tab=pasc_results,param="p",index = 1:nrow(pasc_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pasc.psi.ma,file="mhi_pasc_psi.csv",sep=",")
write.table(pasc.p.ma,file="mhi_pasc_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PEAS")
getwd()

peas_count<-read.csv("PEAS_count.csv")

peas_count<-data.frame(peas_count,row.names = 1)

peas<-createPao(data=peas_count,unitcov=hab,survcov=obs)

is.pao(peas)

names(peas)
class(peas)

peas$unitcov
peas$survcov

mod1_peas<-occMod(model=list(psi~1,p~1),data=peas,type="so")
mod2_peas<-occMod(model=list(psi~Lat,p~1),data=peas,type="so")
mod3_peas<-occMod(model=list(psi~Long,p~1),data=peas,type="so")
mod4_peas<-occMod(model=list(psi~Lat+Long,p~1),data=peas,type="so")
mod5_peas<-occMod(model=list(psi~Hab,p~1),data=peas,type="so")
mod6_peas<-occMod(model=list(psi~Hab+Depth,p~1),data=peas,type="so")
mod7_peas<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=peas,type="so")
mod8_peas<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=peas,type="so")
mod9_peas<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=peas,type="so")
mod10_peas<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=peas,type="so")
mod11_peas<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=peas,type="so")
mod12_peas<-occMod(model=list(psi~1,p~Effort),data=peas,type="so")
mod13_peas<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=peas,type="so")
mod14_peas<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=peas,type="so")
mod15_peas<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=peas,type="so")
mod16_peas<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=peas,type="so")
mod17_peas<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=peas,type="so")
mod18_peas<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=peas,type="so")
mod19_peas<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=peas,type="so")
mod20_peas<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=peas,type="so")

peas_models<-list(mod1_peas,mod2_peas,mod3_peas,mod4_peas,mod5_peas,mod6_peas,mod7_peas,mod8_peas,mod9_peas,mod10_peas,mod11_peas,mod12_peas,mod13_peas,mod14_peas,mod15_peas,mod16_peas,mod17_peas,mod18_peas,mod19_peas,mod20_peas)
peas_results<-createAicTable(peas_models)
summary(peas_results)
capture.output(peas_results,file="mhi_peas.txt")

write.table((peas_results[["table"]]),file = "mhi_peas_AICTable.csv",sep = ",")

peas.psi.ma<-modAvg(aic.tab=peas_results,param="psi",index = 1:nrow(peas_results$table),conf = 0.95,predict = F,global_mhi)
peas.p.ma<-modAvg(aic.tab=peas_results,param="p",index = 1:nrow(peas_results$table),conf = 0.95,predict = F,global_mhi)

write.table(peas.psi.ma,file="mhi_peas_psi.csv",sep=",")
write.table(peas.p.ma,file="mhi_peas_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PESP")
getwd()

pesp_count<-read.csv("PESP_count.csv")

pesp_count<-data.frame(pesp_count,row.names = 1)

pesp<-createPao(data=pesp_count,unitcov=hab,survcov=obs)

is.pao(pesp)

names(pesp)
class(pesp)

pesp$unitcov
pesp$survcov

mod1_pesp<-occMod(model=list(psi~1,p~1),data=pesp,type="so")
mod2_pesp<-occMod(model=list(psi~Lat,p~1),data=pesp,type="so")
mod3_pesp<-occMod(model=list(psi~Long,p~1),data=pesp,type="so")
mod4_pesp<-occMod(model=list(psi~Lat+Long,p~1),data=pesp,type="so")
mod5_pesp<-occMod(model=list(psi~Hab,p~1),data=pesp,type="so")
mod6_pesp<-occMod(model=list(psi~Hab+Depth,p~1),data=pesp,type="so")
mod7_pesp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pesp,type="so")
mod8_pesp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pesp,type="so")
mod9_pesp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pesp,type="so")
mod10_pesp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pesp,type="so")
mod11_pesp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pesp,type="so")
mod12_pesp<-occMod(model=list(psi~1,p~Effort),data=pesp,type="so")
mod13_pesp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pesp,type="so")
mod14_pesp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pesp,type="so")
mod15_pesp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pesp,type="so")
mod16_pesp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pesp,type="so")
mod17_pesp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pesp,type="so")
mod18_pesp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pesp,type="so")
mod19_pesp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pesp,type="so")
mod20_pesp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pesp,type="so")

pesp_models<-list(mod1_pesp,mod2_pesp,mod3_pesp,mod4_pesp,mod5_pesp,mod6_pesp,mod7_pesp,mod8_pesp,mod9_pesp,mod10_pesp,mod11_pesp,mod12_pesp,mod13_pesp,mod14_pesp,mod15_pesp,mod16_pesp,mod17_pesp,mod18_pesp,mod19_pesp,mod20_pesp)
pesp_results<-createAicTable(pesp_models)
summary(pesp_results)
capture.output(pesp_results,file="mhi_pesp.txt")

write.table((pesp_results[["table"]]),file = "mhi_pesp_AICTable.csv",sep = ",")

pesp.psi.ma<-modAvg(aic.tab=pesp_results,param="psi",index = 1:nrow(pesp_results$table),conf = 0.95,predict = F,global_mhi)
pesp.p.ma<-modAvg(aic.tab=pesp_results,param="p",index = 1:nrow(pesp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pesp.psi.ma,file="mhi_pesp_psi.csv",sep=",")
write.table(pesp.p.ma,file="mhi_pesp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PLEW")
getwd()

plew_count<-read.csv("PLEW_count.csv")

plew_count<-data.frame(plew_count,row.names = 1)

plew<-createPao(data=plew_count,unitcov=hab,survcov=obs)

is.pao(plew)

names(plew)
class(plew)

plew$unitcov
plew$survcov

mod1_plew<-occMod(model=list(psi~1,p~1),data=plew,type="so")
mod2_plew<-occMod(model=list(psi~Lat,p~1),data=plew,type="so")
mod3_plew<-occMod(model=list(psi~Long,p~1),data=plew,type="so")
mod4_plew<-occMod(model=list(psi~Lat+Long,p~1),data=plew,type="so")
mod5_plew<-occMod(model=list(psi~Hab,p~1),data=plew,type="so")
mod6_plew<-occMod(model=list(psi~Hab+Depth,p~1),data=plew,type="so")
mod7_plew<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=plew,type="so")
mod8_plew<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=plew,type="so")
mod9_plew<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=plew,type="so")
mod10_plew<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=plew,type="so")
mod11_plew<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=plew,type="so")
mod12_plew<-occMod(model=list(psi~1,p~Effort),data=plew,type="so")
mod13_plew<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=plew,type="so")
mod14_plew<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=plew,type="so")
mod15_plew<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=plew,type="so")
mod16_plew<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=plew,type="so")
mod17_plew<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=plew,type="so")
mod18_plew<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=plew,type="so")
mod19_plew<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=plew,type="so")
mod20_plew<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=plew,type="so")

plew_models<-list(mod1_plew,mod2_plew,mod3_plew,mod4_plew,mod5_plew,mod6_plew,mod7_plew,mod8_plew,mod9_plew,mod10_plew,mod11_plew,mod12_plew,mod13_plew,mod14_plew,mod15_plew,mod16_plew,mod17_plew,mod18_plew,mod19_plew,mod20_plew)
plew_results<-createAicTable(plew_models)
summary(plew_results)
capture.output(plew_results,file="mhi_plew.txt")

write.table((plew_results[["table"]]),file = "mhi_plew_AICTable.csv",sep = ",")

plew.psi.ma<-modAvg(aic.tab=plew_results,param="psi",index = 1:nrow(plew_results$table),conf = 0.95,predict = F,global_mhi)
plew.p.ma<-modAvg(aic.tab=plew_results,param="p",index = 1:nrow(plew_results$table),conf = 0.95,predict = F,global_mhi)

write.table(plew.psi.ma,file="mhi_plew_psi.csv",sep=",")
write.table(plew.p.ma,file="mhi_plew_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PLGO")
getwd()

plgo_count<-read.csv("PLGO_count.csv")

plgo_count<-data.frame(plgo_count,row.names = 1)

plgo<-createPao(data=plgo_count,unitcov=hab,survcov=obs)

is.pao(plgo)

names(plgo)
class(plgo)

plgo$unitcov
plgo$survcov

mod1_plgo<-occMod(model=list(psi~1,p~1),data=plgo,type="so")
mod2_plgo<-occMod(model=list(psi~Lat,p~1),data=plgo,type="so")
mod3_plgo<-occMod(model=list(psi~Long,p~1),data=plgo,type="so")
mod4_plgo<-occMod(model=list(psi~Lat+Long,p~1),data=plgo,type="so")
mod5_plgo<-occMod(model=list(psi~Hab,p~1),data=plgo,type="so")
mod6_plgo<-occMod(model=list(psi~Hab+Depth,p~1),data=plgo,type="so")
mod7_plgo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=plgo,type="so")
mod8_plgo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=plgo,type="so")
mod9_plgo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=plgo,type="so")
mod10_plgo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=plgo,type="so")
mod11_plgo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=plgo,type="so")
mod12_plgo<-occMod(model=list(psi~1,p~Effort),data=plgo,type="so")
mod13_plgo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=plgo,type="so")
mod14_plgo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=plgo,type="so")
mod15_plgo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=plgo,type="so")
mod16_plgo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=plgo,type="so")
mod17_plgo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=plgo,type="so")
mod18_plgo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=plgo,type="so")
mod19_plgo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=plgo,type="so")
mod20_plgo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=plgo,type="so")

plgo_models<-list(mod1_plgo,mod2_plgo,mod3_plgo,mod4_plgo,mod5_plgo,mod6_plgo,mod7_plgo,mod8_plgo,mod9_plgo,mod10_plgo,mod11_plgo,mod12_plgo,mod13_plgo,mod14_plgo,mod15_plgo,mod16_plgo,mod17_plgo,mod18_plgo,mod19_plgo,mod20_plgo)
plgo_results<-createAicTable(plgo_models)
summary(plgo_results)
capture.output(plgo_results,file="mhi_plgo.txt")

write.table((plgo_results[["table"]]),file = "mhi_plgo_AICTable.csv",sep = ",")

plgo.psi.ma<-modAvg(aic.tab=plgo_results,param="psi",index = 1:nrow(plgo_results$table),conf = 0.95,predict = F,global_mhi)
plgo.p.ma<-modAvg(aic.tab=plgo_results,param="p",index = 1:nrow(plgo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(plgo.psi.ma,file="mhi_plgo_psi.csv",sep=",")
write.table(plgo.p.ma,file="mhi_plgo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PLIM")
getwd()

plim_count<-read.csv("PLIM_count.csv")

plim_count<-data.frame(plim_count,row.names = 1)

plim<-createPao(data=plim_count,unitcov=hab,survcov=obs)

is.pao(plim)

names(plim)
class(plim)

plim$unitcov
plim$survcov

mod1_plim<-occMod(model=list(psi~1,p~1),data=plim,type="so")
mod2_plim<-occMod(model=list(psi~Lat,p~1),data=plim,type="so")
mod3_plim<-occMod(model=list(psi~Long,p~1),data=plim,type="so")
mod4_plim<-occMod(model=list(psi~Lat+Long,p~1),data=plim,type="so")
mod5_plim<-occMod(model=list(psi~Hab,p~1),data=plim,type="so")
mod6_plim<-occMod(model=list(psi~Hab+Depth,p~1),data=plim,type="so")
mod7_plim<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=plim,type="so")
mod8_plim<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=plim,type="so")
mod9_plim<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=plim,type="so")
mod10_plim<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=plim,type="so")
mod11_plim<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=plim,type="so")
mod12_plim<-occMod(model=list(psi~1,p~Effort),data=plim,type="so")
mod13_plim<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=plim,type="so")
mod14_plim<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=plim,type="so")
mod15_plim<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=plim,type="so")
mod16_plim<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=plim,type="so")
mod17_plim<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=plim,type="so")
mod18_plim<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=plim,type="so")
mod19_plim<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=plim,type="so")
mod20_plim<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=plim,type="so")

plim_models<-list(mod1_plim,mod2_plim,mod3_plim,mod4_plim,mod5_plim,mod6_plim,mod7_plim,mod8_plim,mod9_plim,mod10_plim,mod11_plim,mod12_plim,mod13_plim,mod14_plim,mod15_plim,mod16_plim,mod17_plim,mod18_plim,mod19_plim,mod20_plim)
plim_results<-createAicTable(plim_models)
summary(plim_results)
capture.output(plim_results,file="mhi_plim.txt")

write.table((plim_results[["table"]]),file = "mhi_plim_AICTable.csv",sep = ",")

plim.psi.ma<-modAvg(aic.tab=plim_results,param="psi",index = 1:nrow(plim_results$table),conf = 0.95,predict = F,global_mhi)
plim.p.ma<-modAvg(aic.tab=plim_results,param="p",index = 1:nrow(plim_results$table),conf = 0.95,predict = F,global_mhi)

write.table(plim.psi.ma,file="mhi_plim_psi.csv",sep=",")
write.table(plim.p.ma,file="mhi_plim_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PLJO")
getwd()

pljo_count<-read.csv("PLJO_count.csv")

pljo_count<-data.frame(pljo_count,row.names = 1)

pljo<-createPao(data=pljo_count,unitcov=hab,survcov=obs)

is.pao(pljo)

names(pljo)
class(pljo)

pljo$unitcov
pljo$survcov

mod1_pljo<-occMod(model=list(psi~1,p~1),data=pljo,type="so")
mod2_pljo<-occMod(model=list(psi~Lat,p~1),data=pljo,type="so")
mod3_pljo<-occMod(model=list(psi~Long,p~1),data=pljo,type="so")
mod4_pljo<-occMod(model=list(psi~Lat+Long,p~1),data=pljo,type="so")
mod5_pljo<-occMod(model=list(psi~Hab,p~1),data=pljo,type="so")
mod6_pljo<-occMod(model=list(psi~Hab+Depth,p~1),data=pljo,type="so")
mod7_pljo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pljo,type="so")
mod8_pljo<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pljo,type="so")
mod9_pljo<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pljo,type="so")
mod10_pljo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pljo,type="so")
mod11_pljo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pljo,type="so")
mod12_pljo<-occMod(model=list(psi~1,p~Effort),data=pljo,type="so")
mod13_pljo<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pljo,type="so")
mod14_pljo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pljo,type="so")
mod15_pljo<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pljo,type="so")
mod16_pljo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pljo,type="so")
mod17_pljo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pljo,type="so")
mod18_pljo<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pljo,type="so")
mod19_pljo<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pljo,type="so")
mod20_pljo<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pljo,type="so")

pljo_models<-list(mod1_pljo,mod2_pljo,mod3_pljo,mod4_pljo,mod5_pljo,mod6_pljo,mod7_pljo,mod8_pljo,mod9_pljo,mod10_pljo,mod11_pljo,mod12_pljo,mod13_pljo,mod14_pljo,mod15_pljo,mod16_pljo,mod17_pljo,mod18_pljo,mod19_pljo,mod20_pljo)
pljo_results<-createAicTable(pljo_models)
summary(pljo_results)
capture.output(pljo_results,file="mhi_pljo.txt")

write.table((pljo_results[["table"]]),file = "mhi_pljo_AICTable.csv",sep = ",")

pljo.psi.ma<-modAvg(aic.tab=pljo_results,param="psi",index = 1:nrow(pljo_results$table),conf = 0.95,predict = F,global_mhi)
pljo.p.ma<-modAvg(aic.tab=pljo_results,param="p",index = 1:nrow(pljo_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pljo.psi.ma,file="mhi_pljo_psi.csv",sep=",")
write.table(pljo.p.ma,file="mhi_pljo_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PLSI")
getwd()

plsi_count<-read.csv("PLSI_count.csv")

plsi_count<-data.frame(plsi_count,row.names = 1)

plsi<-createPao(data=plsi_count,unitcov=hab,survcov=obs)

is.pao(plsi)

names(plsi)
class(plsi)

plsi$unitcov
plsi$survcov

mod1_plsi<-occMod(model=list(psi~1,p~1),data=plsi,type="so")
mod2_plsi<-occMod(model=list(psi~Lat,p~1),data=plsi,type="so")
mod3_plsi<-occMod(model=list(psi~Long,p~1),data=plsi,type="so")
mod4_plsi<-occMod(model=list(psi~Lat+Long,p~1),data=plsi,type="so")
mod5_plsi<-occMod(model=list(psi~Hab,p~1),data=plsi,type="so")
mod6_plsi<-occMod(model=list(psi~Hab+Depth,p~1),data=plsi,type="so")
mod7_plsi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=plsi,type="so")
mod8_plsi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=plsi,type="so")
mod9_plsi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=plsi,type="so")
mod10_plsi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=plsi,type="so")
mod11_plsi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=plsi,type="so")
mod12_plsi<-occMod(model=list(psi~1,p~Effort),data=plsi,type="so")
mod13_plsi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=plsi,type="so")
mod14_plsi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=plsi,type="so")
mod15_plsi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=plsi,type="so")
mod16_plsi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=plsi,type="so")
mod17_plsi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=plsi,type="so")
mod18_plsi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=plsi,type="so")
mod19_plsi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=plsi,type="so")
mod20_plsi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=plsi,type="so")

plsi_models<-list(mod1_plsi,mod2_plsi,mod3_plsi,mod4_plsi,mod5_plsi,mod6_plsi,mod7_plsi,mod8_plsi,mod9_plsi,mod10_plsi,mod11_plsi,mod12_plsi,mod13_plsi,mod14_plsi,mod15_plsi,mod16_plsi,mod17_plsi,mod18_plsi,mod19_plsi,mod20_plsi)
plsi_results<-createAicTable(plsi_models)
summary(plsi_results)
capture.output(plsi_results,file="mhi_plsi.txt")

write.table((plsi_results[["table"]]),file = "mhi_plsi_AICTable.csv",sep = ",")

plsi.psi.ma<-modAvg(aic.tab=plsi_results,param="psi",index = 1:nrow(plsi_results$table),conf = 0.95,predict = F,global_mhi)
plsi.p.ma<-modAvg(aic.tab=plsi_results,param="p",index = 1:nrow(plsi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(plsi.psi.ma,file="mhi_plsi_psi.csv",sep=",")
write.table(plsi.p.ma,file="mhi_plsi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PRME")
getwd()

prme_count<-read.csv("PRME_count.csv")

prme_count<-data.frame(prme_count,row.names = 1)

prme<-createPao(data=prme_count,unitcov=hab,survcov=obs)

is.pao(prme)

names(prme)
class(prme)

prme$unitcov
prme$survcov

mod1_prme<-occMod(model=list(psi~1,p~1),data=prme,type="so")
mod2_prme<-occMod(model=list(psi~Lat,p~1),data=prme,type="so")
mod3_prme<-occMod(model=list(psi~Long,p~1),data=prme,type="so")
mod4_prme<-occMod(model=list(psi~Lat+Long,p~1),data=prme,type="so")
mod5_prme<-occMod(model=list(psi~Hab,p~1),data=prme,type="so")
mod6_prme<-occMod(model=list(psi~Hab+Depth,p~1),data=prme,type="so")
mod7_prme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=prme,type="so")
mod8_prme<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=prme,type="so")
mod9_prme<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=prme,type="so")
mod10_prme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=prme,type="so")
mod11_prme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=prme,type="so")
mod12_prme<-occMod(model=list(psi~1,p~Effort),data=prme,type="so")
mod13_prme<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=prme,type="so")
mod14_prme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=prme,type="so")
mod15_prme<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=prme,type="so")
mod16_prme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=prme,type="so")
mod17_prme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=prme,type="so")
mod18_prme<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=prme,type="so")
mod19_prme<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=prme,type="so")
mod20_prme<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=prme,type="so")

prme_models<-list(mod1_prme,mod2_prme,mod3_prme,mod4_prme,mod5_prme,mod6_prme,mod7_prme,mod8_prme,mod9_prme,mod10_prme,mod11_prme,mod12_prme,mod13_prme,mod14_prme,mod15_prme,mod16_prme,mod17_prme,mod18_prme,mod19_prme,mod20_prme)
prme_results<-createAicTable(prme_models)
summary(prme_results)
capture.output(prme_results,file="mhi_prme.txt")

write.table((prme_results[["table"]]),file = "mhi_prme_AICTable.csv",sep = ",")

prme.psi.ma<-modAvg(aic.tab=prme_results,param="psi",index = 1:nrow(prme_results$table),conf = 0.95,predict = F,global_mhi)
prme.p.ma<-modAvg(aic.tab=prme_results,param="p",index = 1:nrow(prme_results$table),conf = 0.95,predict = F,global_mhi)

write.table(prme.psi.ma,file="mhi_prme_psi.csv",sep=",")
write.table(prme.p.ma,file="mhi_prme_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PSBI")
getwd()

psbi_count<-read.csv("PSBI_count.csv")

psbi_count<-data.frame(psbi_count,row.names = 1)

psbi<-createPao(data=psbi_count,unitcov=hab,survcov=obs)

is.pao(psbi)

names(psbi)
class(psbi)

psbi$unitcov
psbi$survcov

mod1_psbi<-occMod(model=list(psi~1,p~1),data=psbi,type="so")
mod2_psbi<-occMod(model=list(psi~Lat,p~1),data=psbi,type="so")
mod3_psbi<-occMod(model=list(psi~Long,p~1),data=psbi,type="so")
mod4_psbi<-occMod(model=list(psi~Lat+Long,p~1),data=psbi,type="so")
mod5_psbi<-occMod(model=list(psi~Hab,p~1),data=psbi,type="so")
mod6_psbi<-occMod(model=list(psi~Hab+Depth,p~1),data=psbi,type="so")
mod7_psbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=psbi,type="so")
mod8_psbi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=psbi,type="so")
mod9_psbi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=psbi,type="so")
mod10_psbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=psbi,type="so")
mod11_psbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=psbi,type="so")
mod12_psbi<-occMod(model=list(psi~1,p~Effort),data=psbi,type="so")
mod13_psbi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=psbi,type="so")
mod14_psbi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=psbi,type="so")
mod15_psbi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=psbi,type="so")
mod16_psbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=psbi,type="so")
mod17_psbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=psbi,type="so")
mod18_psbi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=psbi,type="so")
mod19_psbi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=psbi,type="so")
mod20_psbi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=psbi,type="so")

psbi_models<-list(mod1_psbi,mod2_psbi,mod3_psbi,mod4_psbi,mod5_psbi,mod6_psbi,mod7_psbi,mod8_psbi,mod9_psbi,mod10_psbi,mod11_psbi,mod12_psbi,mod13_psbi,mod14_psbi,mod15_psbi,mod16_psbi,mod17_psbi,mod18_psbi,mod19_psbi,mod20_psbi)
psbi_results<-createAicTable(psbi_models)
summary(psbi_results)
capture.output(psbi_results,file="mhi_psbi.txt")

write.table((psbi_results[["table"]]),file = "mhi_psbi_AICTable.csv",sep = ",")

psbi.psi.ma<-modAvg(aic.tab=psbi_results,param="psi",index = 1:nrow(psbi_results$table),conf = 0.95,predict = F,global_mhi)
psbi.p.ma<-modAvg(aic.tab=psbi_results,param="p",index = 1:nrow(psbi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(psbi.psi.ma,file="mhi_psbi_psi.csv",sep=",")
write.table(psbi.p.ma,file="mhi_psbi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PSCE")
getwd()

psce_count<-read.csv("PSCE_count.csv")

psce_count<-data.frame(psce_count,row.names = 1)

psce<-createPao(data=psce_count,unitcov=hab,survcov=obs)

is.pao(psce)

names(psce)
class(psce)

psce$unitcov
psce$survcov

mod1_psce<-occMod(model=list(psi~1,p~1),data=psce,type="so")
mod2_psce<-occMod(model=list(psi~Lat,p~1),data=psce,type="so")
mod3_psce<-occMod(model=list(psi~Long,p~1),data=psce,type="so")
mod4_psce<-occMod(model=list(psi~Lat+Long,p~1),data=psce,type="so")
mod5_psce<-occMod(model=list(psi~Hab,p~1),data=psce,type="so")
mod6_psce<-occMod(model=list(psi~Hab+Depth,p~1),data=psce,type="so")
mod7_psce<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=psce,type="so")
mod8_psce<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=psce,type="so")
mod9_psce<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=psce,type="so")
mod10_psce<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=psce,type="so")
mod11_psce<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=psce,type="so")
mod12_psce<-occMod(model=list(psi~1,p~Effort),data=psce,type="so")
mod13_psce<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=psce,type="so")
mod14_psce<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=psce,type="so")
mod15_psce<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=psce,type="so")
mod16_psce<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=psce,type="so")
mod17_psce<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=psce,type="so")
mod18_psce<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=psce,type="so")
mod19_psce<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=psce,type="so")
mod20_psce<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=psce,type="so")

psce_models<-list(mod1_psce,mod2_psce,mod3_psce,mod4_psce,mod5_psce,mod6_psce,mod7_psce,mod8_psce,mod9_psce,mod10_psce,mod11_psce,mod12_psce,mod13_psce,mod14_psce,mod15_psce,mod16_psce,mod17_psce,mod18_psce,mod19_psce,mod20_psce)
psce_results<-createAicTable(psce_models)
summary(psce_results)
capture.output(psce_results,file="mhi_psce.txt")

write.table((psce_results[["table"]]),file = "mhi_psce_AICTable.csv",sep = ",")

psce.psi.ma<-modAvg(aic.tab=psce_results,param="psi",index = 1:nrow(psce_results$table),conf = 0.95,predict = F,global_mhi)
psce.p.ma<-modAvg(aic.tab=psce_results,param="p",index = 1:nrow(psce_results$table),conf = 0.95,predict = F,global_mhi)

write.table(psce.psi.ma,file="mhi_psce_psi.csv",sep=",")
write.table(psce.p.ma,file="mhi_psce_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PSEV")
getwd()

psev_count<-read.csv("PSEV_count.csv")

psev_count<-data.frame(psev_count,row.names = 1)

psev<-createPao(data=psev_count,unitcov=hab,survcov=obs)

is.pao(psev)

names(psev)
class(psev)

psev$unitcov
psev$survcov

mod1_psev<-occMod(model=list(psi~1,p~1),data=psev,type="so")
mod2_psev<-occMod(model=list(psi~Lat,p~1),data=psev,type="so")
mod3_psev<-occMod(model=list(psi~Long,p~1),data=psev,type="so")
mod4_psev<-occMod(model=list(psi~Lat+Long,p~1),data=psev,type="so")
mod5_psev<-occMod(model=list(psi~Hab,p~1),data=psev,type="so")
mod6_psev<-occMod(model=list(psi~Hab+Depth,p~1),data=psev,type="so")
mod7_psev<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=psev,type="so")
mod8_psev<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=psev,type="so")
mod9_psev<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=psev,type="so")
mod10_psev<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=psev,type="so")
mod11_psev<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=psev,type="so")
mod12_psev<-occMod(model=list(psi~1,p~Effort),data=psev,type="so")
mod13_psev<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=psev,type="so")
mod14_psev<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=psev,type="so")
mod15_psev<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=psev,type="so")
mod16_psev<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=psev,type="so")
mod17_psev<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=psev,type="so")
mod18_psev<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=psev,type="so")
mod19_psev<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=psev,type="so")
mod20_psev<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=psev,type="so")

psev_models<-list(mod1_psev,mod2_psev,mod3_psev,mod4_psev,mod5_psev,mod6_psev,mod7_psev,mod8_psev,mod9_psev,mod10_psev,mod11_psev,mod12_psev,mod13_psev,mod14_psev,mod15_psev,mod16_psev,mod17_psev,mod18_psev,mod19_psev,mod20_psev)
psev_results<-createAicTable(psev_models)
summary(psev_results)
capture.output(psev_results,file="mhi_psev.txt")

write.table((psev_results[["table"]]),file = "mhi_psev_AICTable.csv",sep = ",")

psev.psi.ma<-modAvg(aic.tab=psev_results,param="psi",index = 1:nrow(psev_results$table),conf = 0.95,predict = F,global_mhi)
psev.p.ma<-modAvg(aic.tab=psev_results,param="p",index = 1:nrow(psev_results$table),conf = 0.95,predict = F,global_mhi)

write.table(psev.psi.ma,file="mhi_psev_psi.csv",sep=",")
write.table(psev.p.ma,file="mhi_psev_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PSHW")
getwd()

pshw_count<-read.csv("PSHW_count.csv")

pshw_count<-data.frame(pshw_count,row.names = 1)

pshw<-createPao(data=pshw_count,unitcov=hab,survcov=obs)

is.pao(pshw)

names(pshw)
class(pshw)

pshw$unitcov
pshw$survcov

mod1_pshw<-occMod(model=list(psi~1,p~1),data=pshw,type="so")
mod2_pshw<-occMod(model=list(psi~Lat,p~1),data=pshw,type="so")
mod3_pshw<-occMod(model=list(psi~Long,p~1),data=pshw,type="so")
mod4_pshw<-occMod(model=list(psi~Lat+Long,p~1),data=pshw,type="so")
mod5_pshw<-occMod(model=list(psi~Hab,p~1),data=pshw,type="so")
mod6_pshw<-occMod(model=list(psi~Hab+Depth,p~1),data=pshw,type="so")
mod7_pshw<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pshw,type="so")
mod8_pshw<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pshw,type="so")
mod9_pshw<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pshw,type="so")
mod10_pshw<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pshw,type="so")
mod11_pshw<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pshw,type="so")
mod12_pshw<-occMod(model=list(psi~1,p~Effort),data=pshw,type="so")
mod13_pshw<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pshw,type="so")
mod14_pshw<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pshw,type="so")
mod15_pshw<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pshw,type="so")
mod16_pshw<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pshw,type="so")
mod17_pshw<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pshw,type="so")
mod18_pshw<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pshw,type="so")
mod19_pshw<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pshw,type="so")
mod20_pshw<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pshw,type="so")

pshw_models<-list(mod1_pshw,mod2_pshw,mod3_pshw,mod4_pshw,mod5_pshw,mod6_pshw,mod7_pshw,mod8_pshw,mod9_pshw,mod10_pshw,mod11_pshw,mod12_pshw,mod13_pshw,mod14_pshw,mod15_pshw,mod16_pshw,mod17_pshw,mod18_pshw,mod19_pshw,mod20_pshw)
pshw_results<-createAicTable(pshw_models)
summary(pshw_results)
capture.output(pshw_results,file="mhi_pshw.txt")

write.table((pshw_results[["table"]]),file = "mhi_pshw_AICTable.csv",sep = ",")

pshw.psi.ma<-modAvg(aic.tab=pshw_results,param="psi",index = 1:nrow(pshw_results$table),conf = 0.95,predict = F,global_mhi)
pshw.p.ma<-modAvg(aic.tab=pshw_results,param="p",index = 1:nrow(pshw_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pshw.psi.ma,file="mhi_pshw_psi.csv",sep=",")
write.table(pshw.p.ma,file="mhi_pshw_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PSOC")
getwd()

psoc_count<-read.csv("PSOC_count.csv")

psoc_count<-data.frame(psoc_count,row.names = 1)

psoc<-createPao(data=psoc_count,unitcov=hab,survcov=obs)

is.pao(psoc)

names(psoc)
class(psoc)

psoc$unitcov
psoc$survcov

mod1_psoc<-occMod(model=list(psi~1,p~1),data=psoc,type="so")
mod2_psoc<-occMod(model=list(psi~Lat,p~1),data=psoc,type="so")
mod3_psoc<-occMod(model=list(psi~Long,p~1),data=psoc,type="so")
mod4_psoc<-occMod(model=list(psi~Lat+Long,p~1),data=psoc,type="so")
mod5_psoc<-occMod(model=list(psi~Hab,p~1),data=psoc,type="so")
mod6_psoc<-occMod(model=list(psi~Hab+Depth,p~1),data=psoc,type="so")
mod7_psoc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=psoc,type="so")
mod8_psoc<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=psoc,type="so")
mod9_psoc<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=psoc,type="so")
mod10_psoc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=psoc,type="so")
mod11_psoc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=psoc,type="so")
mod12_psoc<-occMod(model=list(psi~1,p~Effort),data=psoc,type="so")
mod13_psoc<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=psoc,type="so")
mod14_psoc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=psoc,type="so")
mod15_psoc<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=psoc,type="so")
mod16_psoc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=psoc,type="so")
mod17_psoc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=psoc,type="so")
mod18_psoc<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=psoc,type="so")
mod19_psoc<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=psoc,type="so")
mod20_psoc<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=psoc,type="so")

psoc_models<-list(mod1_psoc,mod2_psoc,mod3_psoc,mod4_psoc,mod5_psoc,mod6_psoc,mod7_psoc,mod8_psoc,mod9_psoc,mod10_psoc,mod11_psoc,mod12_psoc,mod13_psoc,mod14_psoc,mod15_psoc,mod16_psoc,mod17_psoc,mod18_psoc,mod19_psoc,mod20_psoc)
psoc_results<-createAicTable(psoc_models)
summary(psoc_results)
capture.output(psoc_results,file="mhi_psoc.txt")

write.table((psoc_results[["table"]]),file = "mhi_psoc_AICTable.csv",sep = ",")

psoc.psi.ma<-modAvg(aic.tab=psoc_results,param="psi",index = 1:nrow(psoc_results$table),conf = 0.95,predict = F,global_mhi)
psoc.p.ma<-modAvg(aic.tab=psoc_results,param="p",index = 1:nrow(psoc_results$table),conf = 0.95,predict = F,global_mhi)

write.table(psoc.psi.ma,file="mhi_psoc_psi.csv",sep=",")
write.table(psoc.p.ma,file="mhi_psoc_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PSTE")
getwd()

pste_count<-read.csv("PSTE_count.csv")

pste_count<-data.frame(pste_count,row.names = 1)

pste<-createPao(data=pste_count,unitcov=hab,survcov=obs)

is.pao(pste)

names(pste)
class(pste)

pste$unitcov
pste$survcov

mod1_pste<-occMod(model=list(psi~1,p~1),data=pste,type="so")
mod2_pste<-occMod(model=list(psi~Lat,p~1),data=pste,type="so")
mod3_pste<-occMod(model=list(psi~Long,p~1),data=pste,type="so")
mod4_pste<-occMod(model=list(psi~Lat+Long,p~1),data=pste,type="so")
mod5_pste<-occMod(model=list(psi~Hab,p~1),data=pste,type="so")
mod6_pste<-occMod(model=list(psi~Hab+Depth,p~1),data=pste,type="so")
mod7_pste<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pste,type="so")
mod8_pste<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pste,type="so")
mod9_pste<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pste,type="so")
mod10_pste<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pste,type="so")
mod11_pste<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pste,type="so")
mod12_pste<-occMod(model=list(psi~1,p~Effort),data=pste,type="so")
mod13_pste<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pste,type="so")
mod14_pste<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pste,type="so")
mod15_pste<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pste,type="so")
mod16_pste<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pste,type="so")
mod17_pste<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pste,type="so")
mod18_pste<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pste,type="so")
mod19_pste<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pste,type="so")
mod20_pste<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pste,type="so")

pste_models<-list(mod1_pste,mod2_pste,mod3_pste,mod4_pste,mod5_pste,mod6_pste,mod7_pste,mod8_pste,mod9_pste,mod10_pste,mod11_pste,mod12_pste,mod13_pste,mod14_pste,mod15_pste,mod16_pste,mod17_pste,mod18_pste,mod19_pste,mod20_pste)
pste_results<-createAicTable(pste_models)
summary(pste_results)
capture.output(pste_results,file="mhi_pste.txt")

write.table((pste_results[["table"]]),file = "mhi_pste_AICTable.csv",sep = ",")

pste.psi.ma<-modAvg(aic.tab=pste_results,param="psi",index = 1:nrow(pste_results$table),conf = 0.95,predict = F,global_mhi)
pste.p.ma<-modAvg(aic.tab=pste_results,param="p",index = 1:nrow(pste_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pste.psi.ma,file="mhi_pste_psi.csv",sep=",")
write.table(pste.p.ma,file="mhi_pste_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PTHE")
getwd()

pthe_count<-read.csv("PTHE_count.csv")

pthe_count<-data.frame(pthe_count,row.names = 1)

pthe<-createPao(data=pthe_count,unitcov=hab,survcov=obs)

is.pao(pthe)

names(pthe)
class(pthe)

pthe$unitcov
pthe$survcov

mod1_pthe<-occMod(model=list(psi~1,p~1),data=pthe,type="so")
mod2_pthe<-occMod(model=list(psi~Lat,p~1),data=pthe,type="so")
mod3_pthe<-occMod(model=list(psi~Long,p~1),data=pthe,type="so")
mod4_pthe<-occMod(model=list(psi~Lat+Long,p~1),data=pthe,type="so")
mod5_pthe<-occMod(model=list(psi~Hab,p~1),data=pthe,type="so")
mod6_pthe<-occMod(model=list(psi~Hab+Depth,p~1),data=pthe,type="so")
mod7_pthe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=pthe,type="so")
mod8_pthe<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=pthe,type="so")
mod9_pthe<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=pthe,type="so")
mod10_pthe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pthe,type="so")
mod11_pthe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pthe,type="so")
mod12_pthe<-occMod(model=list(psi~1,p~Effort),data=pthe,type="so")
mod13_pthe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pthe,type="so")
mod14_pthe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=pthe,type="so")
mod15_pthe<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=pthe,type="so")
mod16_pthe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=pthe,type="so")
mod17_pthe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=pthe,type="so")
mod18_pthe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=pthe,type="so")
mod19_pthe<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=pthe,type="so")
mod20_pthe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=pthe,type="so")

pthe_models<-list(mod1_pthe,mod2_pthe,mod3_pthe,mod4_pthe,mod5_pthe,mod6_pthe,mod7_pthe,mod8_pthe,mod9_pthe,mod10_pthe,mod11_pthe,mod12_pthe,mod13_pthe,mod14_pthe,mod15_pthe,mod16_pthe,mod17_pthe,mod18_pthe,mod19_pthe,mod20_pthe)
pthe_results<-createAicTable(pthe_models)
summary(pthe_results)
capture.output(pthe_results,file="mhi_pthe.txt")

write.table((pthe_results[["table"]]),file = "mhi_pthe_AICTable.csv",sep = ",")

pthe.psi.ma<-modAvg(aic.tab=pthe_results,param="psi",index = 1:nrow(pthe_results$table),conf = 0.95,predict = F,global_mhi)
pthe.p.ma<-modAvg(aic.tab=pthe_results,param="p",index = 1:nrow(pthe_results$table),conf = 0.95,predict = F,global_mhi)

write.table(pthe.psi.ma,file="mhi_pthe_psi.csv",sep=",")
write.table(pthe.p.ma,file="mhi_pthe_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PTSP")
getwd()

ptsp_count<-read.csv("PTSP_count.csv")

ptsp_count<-data.frame(ptsp_count,row.names = 1)

ptsp<-createPao(data=ptsp_count,unitcov=hab,survcov=obs)

is.pao(ptsp)

names(ptsp)
class(ptsp)

ptsp$unitcov
ptsp$survcov

mod1_ptsp<-occMod(model=list(psi~1,p~1),data=ptsp,type="so")
mod2_ptsp<-occMod(model=list(psi~Lat,p~1),data=ptsp,type="so")
mod3_ptsp<-occMod(model=list(psi~Long,p~1),data=ptsp,type="so")
mod4_ptsp<-occMod(model=list(psi~Lat+Long,p~1),data=ptsp,type="so")
mod5_ptsp<-occMod(model=list(psi~Hab,p~1),data=ptsp,type="so")
mod6_ptsp<-occMod(model=list(psi~Hab+Depth,p~1),data=ptsp,type="so")
mod7_ptsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ptsp,type="so")
mod8_ptsp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ptsp,type="so")
mod9_ptsp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ptsp,type="so")
mod10_ptsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ptsp,type="so")
mod11_ptsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ptsp,type="so")
mod12_ptsp<-occMod(model=list(psi~1,p~Effort),data=ptsp,type="so")
mod13_ptsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ptsp,type="so")
mod14_ptsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ptsp,type="so")
mod15_ptsp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ptsp,type="so")
mod16_ptsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ptsp,type="so")
mod17_ptsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ptsp,type="so")
mod18_ptsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ptsp,type="so")
mod19_ptsp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ptsp,type="so")
mod20_ptsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ptsp,type="so")

ptsp_models<-list(mod1_ptsp,mod2_ptsp,mod3_ptsp,mod4_ptsp,mod5_ptsp,mod6_ptsp,mod7_ptsp,mod8_ptsp,mod9_ptsp,mod10_ptsp,mod11_ptsp,mod12_ptsp,mod13_ptsp,mod14_ptsp,mod15_ptsp,mod16_ptsp,mod17_ptsp,mod18_ptsp,mod19_ptsp,mod20_ptsp)
ptsp_results<-createAicTable(ptsp_models)
summary(ptsp_results)
capture.output(ptsp_results,file="mhi_ptsp.txt")

write.table((ptsp_results[["table"]]),file = "mhi_ptsp_AICTable.csv",sep = ",")

ptsp.psi.ma<-modAvg(aic.tab=ptsp_results,param="psi",index = 1:nrow(ptsp_results$table),conf = 0.95,predict = F,global_mhi)
ptsp.p.ma<-modAvg(aic.tab=ptsp_results,param="p",index = 1:nrow(ptsp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(ptsp.psi.ma,file="mhi_ptsp_psi.csv",sep=",")
write.table(ptsp.p.ma,file="mhi_ptsp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/PUFF")
getwd()

puff_count<-read.csv("PUFF_count.csv")

puff_count<-data.frame(puff_count,row.names = 1)

puff<-createPao(data=puff_count,unitcov=hab,survcov=obs)

is.pao(puff)

names(puff)
class(puff)

puff$unitcov
puff$survcov

mod1_puff<-occMod(model=list(psi~1,p~1),data=puff,type="so")
mod2_puff<-occMod(model=list(psi~Lat,p~1),data=puff,type="so")
mod3_puff<-occMod(model=list(psi~Long,p~1),data=puff,type="so")
mod4_puff<-occMod(model=list(psi~Lat+Long,p~1),data=puff,type="so")
mod5_puff<-occMod(model=list(psi~Hab,p~1),data=puff,type="so")
mod6_puff<-occMod(model=list(psi~Hab+Depth,p~1),data=puff,type="so")
mod7_puff<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=puff,type="so")
mod8_puff<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=puff,type="so")
mod9_puff<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=puff,type="so")
mod10_puff<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=puff,type="so")
mod11_puff<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=puff,type="so")
mod12_puff<-occMod(model=list(psi~1,p~Effort),data=puff,type="so")
mod13_puff<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=puff,type="so")
mod14_puff<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=puff,type="so")
mod15_puff<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=puff,type="so")
mod16_puff<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=puff,type="so")
mod17_puff<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=puff,type="so")
mod18_puff<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=puff,type="so")
mod19_puff<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=puff,type="so")
mod20_puff<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=puff,type="so")

puff_models<-list(mod1_puff,mod2_puff,mod3_puff,mod4_puff,mod5_puff,mod6_puff,mod7_puff,mod8_puff,mod9_puff,mod10_puff,mod11_puff,mod12_puff,mod13_puff,mod14_puff,mod15_puff,mod16_puff,mod17_puff,mod18_puff,mod19_puff,mod20_puff)
puff_results<-createAicTable(puff_models)
summary(puff_results)
capture.output(puff_results,file="mhi_puff.txt")

write.table((puff_results[["table"]]),file = "mhi_puff_AICTable.csv",sep = ",")

puff.psi.ma<-modAvg(aic.tab=puff_results,param="psi",index = 1:nrow(puff_results$table),conf = 0.95,predict = F,global_mhi)
puff.p.ma<-modAvg(aic.tab=puff_results,param="p",index = 1:nrow(puff_results$table),conf = 0.95,predict = F,global_mhi)

write.table(puff.psi.ma,file="mhi_puff_psi.csv",sep=",")
write.table(puff.p.ma,file="mhi_puff_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/RHAC")
getwd()

rhac_count<-read.csv("RHAC_count.csv")

rhac_count<-data.frame(rhac_count,row.names = 1)

rhac<-createPao(data=rhac_count,unitcov=hab,survcov=obs)

is.pao(rhac)

names(rhac)
class(rhac)

rhac$unitcov
rhac$survcov

mod1_rhac<-occMod(model=list(psi~1,p~1),data=rhac,type="so")
mod2_rhac<-occMod(model=list(psi~Lat,p~1),data=rhac,type="so")
mod3_rhac<-occMod(model=list(psi~Long,p~1),data=rhac,type="so")
mod4_rhac<-occMod(model=list(psi~Lat+Long,p~1),data=rhac,type="so")
mod5_rhac<-occMod(model=list(psi~Hab,p~1),data=rhac,type="so")
mod6_rhac<-occMod(model=list(psi~Hab+Depth,p~1),data=rhac,type="so")
mod7_rhac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=rhac,type="so")
mod8_rhac<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=rhac,type="so")
mod9_rhac<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=rhac,type="so")
mod10_rhac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=rhac,type="so")
mod11_rhac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=rhac,type="so")
mod12_rhac<-occMod(model=list(psi~1,p~Effort),data=rhac,type="so")
mod13_rhac<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=rhac,type="so")
mod14_rhac<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=rhac,type="so")
mod15_rhac<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=rhac,type="so")
mod16_rhac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=rhac,type="so")
mod17_rhac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=rhac,type="so")
mod18_rhac<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=rhac,type="so")
mod19_rhac<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=rhac,type="so")
mod20_rhac<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=rhac,type="so")

rhac_models<-list(mod1_rhac,mod2_rhac,mod3_rhac,mod4_rhac,mod5_rhac,mod6_rhac,mod7_rhac,mod8_rhac,mod9_rhac,mod10_rhac,mod11_rhac,mod12_rhac,mod13_rhac,mod14_rhac,mod15_rhac,mod16_rhac,mod17_rhac,mod18_rhac,mod19_rhac,mod20_rhac)
rhac_results<-createAicTable(rhac_models)
summary(rhac_results)
capture.output(rhac_results,file="mhi_rhac.txt")

write.table((rhac_results[["table"]]),file = "mhi_rhac_AICTable.csv",sep = ",")

rhac.psi.ma<-modAvg(aic.tab=rhac_results,param="psi",index = 1:nrow(rhac_results$table),conf = 0.95,predict = F,global_mhi)
rhac.p.ma<-modAvg(aic.tab=rhac_results,param="p",index = 1:nrow(rhac_results$table),conf = 0.95,predict = F,global_mhi)

write.table(rhac.psi.ma,file="mhi_rhac_psi.csv",sep=",")
write.table(rhac.p.ma,file="mhi_rhac_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/RHRE")
getwd()

rhre_count<-read.csv("RHRE_count.csv")

rhre_count<-data.frame(rhre_count,row.names = 1)

rhre<-createPao(data=rhre_count,unitcov=hab,survcov=obs)

is.pao(rhre)

names(rhre)
class(rhre)

rhre$unitcov
rhre$survcov

mod1_rhre<-occMod(model=list(psi~1,p~1),data=rhre,type="so")
mod2_rhre<-occMod(model=list(psi~Lat,p~1),data=rhre,type="so")
mod3_rhre<-occMod(model=list(psi~Long,p~1),data=rhre,type="so")
mod4_rhre<-occMod(model=list(psi~Lat+Long,p~1),data=rhre,type="so")
mod5_rhre<-occMod(model=list(psi~Hab,p~1),data=rhre,type="so")
mod6_rhre<-occMod(model=list(psi~Hab+Depth,p~1),data=rhre,type="so")
mod7_rhre<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=rhre,type="so")
mod8_rhre<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=rhre,type="so")
mod9_rhre<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=rhre,type="so")
mod10_rhre<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=rhre,type="so")
mod11_rhre<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=rhre,type="so")
mod12_rhre<-occMod(model=list(psi~1,p~Effort),data=rhre,type="so")
mod13_rhre<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=rhre,type="so")
mod14_rhre<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=rhre,type="so")
mod15_rhre<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=rhre,type="so")
mod16_rhre<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=rhre,type="so")
mod17_rhre<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=rhre,type="so")
mod18_rhre<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=rhre,type="so")
mod19_rhre<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=rhre,type="so")
mod20_rhre<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=rhre,type="so")

rhre_models<-list(mod1_rhre,mod2_rhre,mod3_rhre,mod4_rhre,mod5_rhre,mod6_rhre,mod7_rhre,mod8_rhre,mod9_rhre,mod10_rhre,mod11_rhre,mod12_rhre,mod13_rhre,mod14_rhre,mod15_rhre,mod16_rhre,mod17_rhre,mod18_rhre,mod19_rhre,mod20_rhre)
rhre_results<-createAicTable(rhre_models)
summary(rhre_results)
capture.output(rhre_results,file="mhi_rhre.txt")

write.table((rhre_results[["table"]]),file = "mhi_rhre_AICTable.csv",sep = ",")

rhre.psi.ma<-modAvg(aic.tab=rhre_results,param="psi",index = 1:nrow(rhre_results$table),conf = 0.95,predict = F,global_mhi)
rhre.p.ma<-modAvg(aic.tab=rhre_results,param="p",index = 1:nrow(rhre_results$table),conf = 0.95,predict = F,global_mhi)

write.table(rhre.psi.ma,file="mhi_rhre_psi.csv",sep=",")
write.table(rhre.p.ma,file="mhi_rhre_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SACA")
getwd()

saca_count<-read.csv("SACA_count.csv")

saca_count<-data.frame(saca_count,row.names = 1)

saca<-createPao(data=saca_count,unitcov=hab,survcov=obs)

is.pao(saca)

names(saca)
class(saca)

saca$unitcov
saca$survcov

mod1_saca<-occMod(model=list(psi~1,p~1),data=saca,type="so")
mod2_saca<-occMod(model=list(psi~Lat,p~1),data=saca,type="so")
mod3_saca<-occMod(model=list(psi~Long,p~1),data=saca,type="so")
mod4_saca<-occMod(model=list(psi~Lat+Long,p~1),data=saca,type="so")
mod5_saca<-occMod(model=list(psi~Hab,p~1),data=saca,type="so")
mod6_saca<-occMod(model=list(psi~Hab+Depth,p~1),data=saca,type="so")
mod7_saca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=saca,type="so")
mod8_saca<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=saca,type="so")
mod9_saca<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=saca,type="so")
mod10_saca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=saca,type="so")
mod11_saca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=saca,type="so")
mod12_saca<-occMod(model=list(psi~1,p~Effort),data=saca,type="so")
mod13_saca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=saca,type="so")
mod14_saca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=saca,type="so")
mod15_saca<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=saca,type="so")
mod16_saca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=saca,type="so")
mod17_saca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=saca,type="so")
mod18_saca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=saca,type="so")
mod19_saca<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=saca,type="so")
mod20_saca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=saca,type="so")

saca_models<-list(mod1_saca,mod2_saca,mod3_saca,mod4_saca,mod5_saca,mod6_saca,mod7_saca,mod8_saca,mod9_saca,mod10_saca,mod11_saca,mod12_saca,mod13_saca,mod14_saca,mod15_saca,mod16_saca,mod17_saca,mod18_saca,mod19_saca,mod20_saca)
saca_results<-createAicTable(saca_models)
summary(saca_results)
capture.output(saca_results,file="mhi_saca.txt")

write.table((saca_results[["table"]]),file = "mhi_saca_AICTable.csv",sep = ",")

saca.psi.ma<-modAvg(aic.tab=saca_results,param="psi",index = 1:nrow(saca_results$table),conf = 0.95,predict = F,global_mhi)
saca.p.ma<-modAvg(aic.tab=saca_results,param="p",index = 1:nrow(saca_results$table),conf = 0.95,predict = F,global_mhi)

write.table(saca.psi.ma,file="mhi_saca_psi.csv",sep=",")
write.table(saca.p.ma,file="mhi_saca_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SADI")
getwd()

sadi_count<-read.csv("SADI_count.csv")

sadi_count<-data.frame(sadi_count,row.names = 1)

sadi<-createPao(data=sadi_count,unitcov=hab,survcov=obs)

is.pao(sadi)

names(sadi)
class(sadi)

sadi$unitcov
sadi$survcov

mod1_sadi<-occMod(model=list(psi~1,p~1),data=sadi,type="so")
mod2_sadi<-occMod(model=list(psi~Lat,p~1),data=sadi,type="so")
mod3_sadi<-occMod(model=list(psi~Long,p~1),data=sadi,type="so")
mod4_sadi<-occMod(model=list(psi~Lat+Long,p~1),data=sadi,type="so")
mod5_sadi<-occMod(model=list(psi~Hab,p~1),data=sadi,type="so")
mod6_sadi<-occMod(model=list(psi~Hab+Depth,p~1),data=sadi,type="so")
mod7_sadi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sadi,type="so")
mod8_sadi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sadi,type="so")
mod9_sadi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sadi,type="so")
mod10_sadi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sadi,type="so")
mod11_sadi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sadi,type="so")
mod12_sadi<-occMod(model=list(psi~1,p~Effort),data=sadi,type="so")
mod13_sadi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sadi,type="so")
mod14_sadi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sadi,type="so")
mod15_sadi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sadi,type="so")
mod16_sadi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sadi,type="so")
mod17_sadi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sadi,type="so")
mod18_sadi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sadi,type="so")
mod19_sadi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sadi,type="so")
mod20_sadi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sadi,type="so")

sadi_models<-list(mod1_sadi,mod2_sadi,mod3_sadi,mod4_sadi,mod5_sadi,mod6_sadi,mod7_sadi,mod8_sadi,mod9_sadi,mod10_sadi,mod11_sadi,mod12_sadi,mod13_sadi,mod14_sadi,mod15_sadi,mod16_sadi,mod17_sadi,mod18_sadi,mod19_sadi,mod20_sadi)
sadi_results<-createAicTable(sadi_models)
summary(sadi_results)
capture.output(sadi_results,file="mhi_sadi.txt")

write.table((sadi_results[["table"]]),file = "mhi_sadi_AICTable.csv",sep = ",")

sadi.psi.ma<-modAvg(aic.tab=sadi_results,param="psi",index = 1:nrow(sadi_results$table),conf = 0.95,predict = F,global_mhi)
sadi.p.ma<-modAvg(aic.tab=sadi_results,param="p",index = 1:nrow(sadi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sadi.psi.ma,file="mhi_sadi_psi.csv",sep=",")
write.table(sadi.p.ma,file="mhi_sadi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SAEN")
getwd()

saen_count<-read.csv("SAEN_count.csv")

saen_count<-data.frame(saen_count,row.names = 1)

saen<-createPao(data=saen_count,unitcov=hab,survcov=obs)

is.pao(saen)

names(saen)
class(saen)

saen$unitcov
saen$survcov

mod1_saen<-occMod(model=list(psi~1,p~1),data=saen,type="so")
mod2_saen<-occMod(model=list(psi~Lat,p~1),data=saen,type="so")
mod3_saen<-occMod(model=list(psi~Long,p~1),data=saen,type="so")
mod4_saen<-occMod(model=list(psi~Lat+Long,p~1),data=saen,type="so")
mod5_saen<-occMod(model=list(psi~Hab,p~1),data=saen,type="so")
mod6_saen<-occMod(model=list(psi~Hab+Depth,p~1),data=saen,type="so")
mod7_saen<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=saen,type="so")
mod8_saen<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=saen,type="so")
mod9_saen<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=saen,type="so")
mod10_saen<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=saen,type="so")
mod11_saen<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=saen,type="so")
mod12_saen<-occMod(model=list(psi~1,p~Effort),data=saen,type="so")
mod13_saen<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=saen,type="so")
mod14_saen<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=saen,type="so")
mod15_saen<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=saen,type="so")
mod16_saen<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=saen,type="so")
mod17_saen<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=saen,type="so")
mod18_saen<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=saen,type="so")
mod19_saen<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=saen,type="so")
mod20_saen<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=saen,type="so")

saen_models<-list(mod1_saen,mod2_saen,mod3_saen,mod4_saen,mod5_saen,mod6_saen,mod7_saen,mod8_saen,mod9_saen,mod10_saen,mod11_saen,mod12_saen,mod13_saen,mod14_saen,mod15_saen,mod16_saen,mod17_saen,mod18_saen,mod19_saen,mod20_saen)
saen_results<-createAicTable(saen_models)
summary(saen_results)
capture.output(saen_results,file="mhi_saen.txt")

write.table((saen_results[["table"]]),file = "mhi_saen_AICTable.csv",sep = ",")

saen.psi.ma<-modAvg(aic.tab=saen_results,param="psi",index = 1:nrow(saen_results$table),conf = 0.95,predict = F,global_mhi)
saen.p.ma<-modAvg(aic.tab=saen_results,param="p",index = 1:nrow(saen_results$table),conf = 0.95,predict = F,global_mhi)

write.table(saen.psi.ma,file="mhi_saen_psi.csv",sep=",")
write.table(saen.p.ma,file="mhi_saen_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SAFL")
getwd()

safl_count<-read.csv("SAFL_count.csv")

safl_count<-data.frame(safl_count,row.names = 1)

safl<-createPao(data=safl_count,unitcov=hab,survcov=obs)

is.pao(safl)

names(safl)
class(safl)

safl$unitcov
safl$survcov

mod1_safl<-occMod(model=list(psi~1,p~1),data=safl,type="so")
mod2_safl<-occMod(model=list(psi~Lat,p~1),data=safl,type="so")
mod3_safl<-occMod(model=list(psi~Long,p~1),data=safl,type="so")
mod4_safl<-occMod(model=list(psi~Lat+Long,p~1),data=safl,type="so")
mod5_safl<-occMod(model=list(psi~Hab,p~1),data=safl,type="so")
mod6_safl<-occMod(model=list(psi~Hab+Depth,p~1),data=safl,type="so")
mod7_safl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=safl,type="so")
mod8_safl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=safl,type="so")
mod9_safl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=safl,type="so")
mod10_safl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=safl,type="so")
mod11_safl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=safl,type="so")
mod12_safl<-occMod(model=list(psi~1,p~Effort),data=safl,type="so")
mod13_safl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=safl,type="so")
mod14_safl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=safl,type="so")
mod15_safl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=safl,type="so")
mod16_safl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=safl,type="so")
mod17_safl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=safl,type="so")
mod18_safl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=safl,type="so")
mod19_safl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=safl,type="so")
mod20_safl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=safl,type="so")

safl_models<-list(mod1_safl,mod2_safl,mod3_safl,mod4_safl,mod5_safl,mod6_safl,mod7_safl,mod8_safl,mod9_safl,mod10_safl,mod11_safl,mod12_safl,mod13_safl,mod14_safl,mod15_safl,mod16_safl,mod17_safl,mod18_safl,mod19_safl,mod20_safl)
safl_results<-createAicTable(safl_models)
summary(safl_results)
capture.output(safl_results,file="mhi_safl.txt")

write.table((safl_results[["table"]]),file = "mhi_safl_AICTable.csv",sep = ",")

safl.psi.ma<-modAvg(aic.tab=safl_results,param="psi",index = 1:nrow(safl_results$table),conf = 0.95,predict = F,global_mhi)
safl.p.ma<-modAvg(aic.tab=safl_results,param="p",index = 1:nrow(safl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(safl.psi.ma,file="mhi_safl_psi.csv",sep=",")
write.table(safl.p.ma,file="mhi_safl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SAOR")
getwd()

saor_count<-read.csv("SAOR_count.csv")

saor_count<-data.frame(saor_count,row.names = 1)

saor<-createPao(data=saor_count,unitcov=hab,survcov=obs)

is.pao(saor)

names(saor)
class(saor)

saor$unitcov
saor$survcov

mod1_saor<-occMod(model=list(psi~1,p~1),data=saor,type="so")
mod2_saor<-occMod(model=list(psi~Lat,p~1),data=saor,type="so")
mod3_saor<-occMod(model=list(psi~Long,p~1),data=saor,type="so")
mod4_saor<-occMod(model=list(psi~Lat+Long,p~1),data=saor,type="so")
mod5_saor<-occMod(model=list(psi~Hab,p~1),data=saor,type="so")
mod6_saor<-occMod(model=list(psi~Hab+Depth,p~1),data=saor,type="so")
mod7_saor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=saor,type="so")
mod8_saor<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=saor,type="so")
mod9_saor<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=saor,type="so")
mod10_saor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=saor,type="so")
mod11_saor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=saor,type="so")
mod12_saor<-occMod(model=list(psi~1,p~Effort),data=saor,type="so")
mod13_saor<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=saor,type="so")
mod14_saor<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=saor,type="so")
mod15_saor<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=saor,type="so")
mod16_saor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=saor,type="so")
mod17_saor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=saor,type="so")
mod18_saor<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=saor,type="so")
mod19_saor<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=saor,type="so")
mod20_saor<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=saor,type="so")

saor_models<-list(mod1_saor,mod2_saor,mod3_saor,mod4_saor,mod5_saor,mod6_saor,mod7_saor,mod8_saor,mod9_saor,mod10_saor,mod11_saor,mod12_saor,mod13_saor,mod14_saor,mod15_saor,mod16_saor,mod17_saor,mod18_saor,mod19_saor,mod20_saor)
saor_results<-createAicTable(saor_models)
summary(saor_results)
capture.output(saor_results,file="mhi_saor.txt")

write.table((saor_results[["table"]]),file = "mhi_saor_AICTable.csv",sep = ",")

saor.psi.ma<-modAvg(aic.tab=saor_results,param="psi",index = 1:nrow(saor_results$table),conf = 0.95,predict = F,global_mhi)
saor.p.ma<-modAvg(aic.tab=saor_results,param="p",index = 1:nrow(saor_results$table),conf = 0.95,predict = F,global_mhi)

write.table(saor.psi.ma,file="mhi_saor_psi.csv",sep=",")
write.table(saor.p.ma,file="mhi_saor_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SAPP")
getwd()

sapp_count<-read.csv("SAPP_count.csv")

sapp_count<-data.frame(sapp_count,row.names = 1)

sapp<-createPao(data=sapp_count,unitcov=hab,survcov=obs)

is.pao(sapp)

names(sapp)
class(sapp)

sapp$unitcov
sapp$survcov

mod1_sapp<-occMod(model=list(psi~1,p~1),data=sapp,type="so")
mod2_sapp<-occMod(model=list(psi~Lat,p~1),data=sapp,type="so")
mod3_sapp<-occMod(model=list(psi~Long,p~1),data=sapp,type="so")
mod4_sapp<-occMod(model=list(psi~Lat+Long,p~1),data=sapp,type="so")
mod5_sapp<-occMod(model=list(psi~Hab,p~1),data=sapp,type="so")
mod6_sapp<-occMod(model=list(psi~Hab+Depth,p~1),data=sapp,type="so")
mod7_sapp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sapp,type="so")
mod8_sapp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sapp,type="so")
mod9_sapp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sapp,type="so")
mod10_sapp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sapp,type="so")
mod11_sapp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sapp,type="so")
mod12_sapp<-occMod(model=list(psi~1,p~Effort),data=sapp,type="so")
mod13_sapp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sapp,type="so")
mod14_sapp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sapp,type="so")
mod15_sapp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sapp,type="so")
mod16_sapp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sapp,type="so")
mod17_sapp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sapp,type="so")
mod18_sapp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sapp,type="so")
mod19_sapp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sapp,type="so")
mod20_sapp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sapp,type="so")

sapp_models<-list(mod1_sapp,mod2_sapp,mod3_sapp,mod4_sapp,mod5_sapp,mod6_sapp,mod7_sapp,mod8_sapp,mod9_sapp,mod10_sapp,mod11_sapp,mod12_sapp,mod13_sapp,mod14_sapp,mod15_sapp,mod16_sapp,mod17_sapp,mod18_sapp,mod19_sapp,mod20_sapp)
sapp_results<-createAicTable(sapp_models)
summary(sapp_results)
capture.output(sapp_results,file="mhi_sapp.txt")

write.table((sapp_results[["table"]]),file = "mhi_sapp_AICTable.csv",sep = ",")

sapp.psi.ma<-modAvg(aic.tab=sapp_results,param="psi",index = 1:nrow(sapp_results$table),conf = 0.95,predict = F,global_mhi)
sapp.p.ma<-modAvg(aic.tab=sapp_results,param="p",index = 1:nrow(sapp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sapp.psi.ma,file="mhi_sapp_psi.csv",sep=",")
write.table(sapp.p.ma,file="mhi_sapp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SASP")
getwd()

sasp_count<-read.csv("SASP_count.csv")

sasp_count<-data.frame(sasp_count,row.names = 1)

sasp<-createPao(data=sasp_count,unitcov=hab,survcov=obs)

is.pao(sasp)

names(sasp)
class(sasp)

sasp$unitcov
sasp$survcov

mod1_sasp<-occMod(model=list(psi~1,p~1),data=sasp,type="so")
mod2_sasp<-occMod(model=list(psi~Lat,p~1),data=sasp,type="so")
mod3_sasp<-occMod(model=list(psi~Long,p~1),data=sasp,type="so")
mod4_sasp<-occMod(model=list(psi~Lat+Long,p~1),data=sasp,type="so")
mod5_sasp<-occMod(model=list(psi~Hab,p~1),data=sasp,type="so")
mod6_sasp<-occMod(model=list(psi~Hab+Depth,p~1),data=sasp,type="so")
mod7_sasp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sasp,type="so")
mod8_sasp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sasp,type="so")
mod9_sasp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sasp,type="so")
mod10_sasp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sasp,type="so")
mod11_sasp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sasp,type="so")
mod12_sasp<-occMod(model=list(psi~1,p~Effort),data=sasp,type="so")
mod13_sasp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sasp,type="so")
mod14_sasp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sasp,type="so")
mod15_sasp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sasp,type="so")
mod16_sasp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sasp,type="so")
mod17_sasp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sasp,type="so")
mod18_sasp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sasp,type="so")
mod19_sasp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sasp,type="so")
mod20_sasp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sasp,type="so")

sasp_models<-list(mod1_sasp,mod2_sasp,mod3_sasp,mod4_sasp,mod5_sasp,mod6_sasp,mod7_sasp,mod8_sasp,mod9_sasp,mod10_sasp,mod11_sasp,mod12_sasp,mod13_sasp,mod14_sasp,mod15_sasp,mod16_sasp,mod17_sasp,mod18_sasp,mod19_sasp,mod20_sasp)
sasp_results<-createAicTable(sasp_models)
summary(sasp_results)
capture.output(sasp_results,file="mhi_sasp.txt")

write.table((sasp_results[["table"]]),file = "mhi_sasp_AICTable.csv",sep = ",")

sasp.psi.ma<-modAvg(aic.tab=sasp_results,param="psi",index = 1:nrow(sasp_results$table),conf = 0.95,predict = F,global_mhi)
sasp.p.ma<-modAvg(aic.tab=sasp_results,param="p",index = 1:nrow(sasp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sasp.psi.ma,file="mhi_sasp_psi.csv",sep=",")
write.table(sasp.p.ma,file="mhi_sasp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SATI")
getwd()

sati_count<-read.csv("SATI_count.csv")

sati_count<-data.frame(sati_count,row.names = 1)

sati<-createPao(data=sati_count,unitcov=hab,survcov=obs)

is.pao(sati)

names(sati)
class(sati)

sati$unitcov
sati$survcov

mod1_sati<-occMod(model=list(psi~1,p~1),data=sati,type="so")
mod2_sati<-occMod(model=list(psi~Lat,p~1),data=sati,type="so")
mod3_sati<-occMod(model=list(psi~Long,p~1),data=sati,type="so")
mod4_sati<-occMod(model=list(psi~Lat+Long,p~1),data=sati,type="so")
mod5_sati<-occMod(model=list(psi~Hab,p~1),data=sati,type="so")
mod6_sati<-occMod(model=list(psi~Hab+Depth,p~1),data=sati,type="so")
mod7_sati<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sati,type="so")
mod8_sati<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sati,type="so")
mod9_sati<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sati,type="so")
mod10_sati<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sati,type="so")
mod11_sati<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sati,type="so")
mod12_sati<-occMod(model=list(psi~1,p~Effort),data=sati,type="so")
mod13_sati<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sati,type="so")
mod14_sati<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sati,type="so")
mod15_sati<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sati,type="so")
mod16_sati<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sati,type="so")
mod17_sati<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sati,type="so")
mod18_sati<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sati,type="so")
mod19_sati<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sati,type="so")
mod20_sati<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sati,type="so")

sati_models<-list(mod1_sati,mod2_sati,mod3_sati,mod4_sati,mod5_sati,mod6_sati,mod7_sati,mod8_sati,mod9_sati,mod10_sati,mod11_sati,mod12_sati,mod13_sati,mod14_sati,mod15_sati,mod16_sati,mod17_sati,mod18_sati,mod19_sati,mod20_sati)
sati_results<-createAicTable(sati_models)
summary(sati_results)
capture.output(sati_results,file="mhi_sati.txt")

write.table((sati_results[["table"]]),file = "mhi_sati_AICTable.csv",sep = ",")

sati.psi.ma<-modAvg(aic.tab=sati_results,param="psi",index = 1:nrow(sati_results$table),conf = 0.95,predict = F,global_mhi)
sati.p.ma<-modAvg(aic.tab=sati_results,param="p",index = 1:nrow(sati_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sati.psi.ma,file="mhi_sati_psi.csv",sep=",")
write.table(sati.p.ma,file="mhi_sati_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SAXA")
getwd()

saxa_count<-read.csv("SAXA_count.csv")

saxa_count<-data.frame(saxa_count,row.names = 1)

saxa<-createPao(data=saxa_count,unitcov=hab,survcov=obs)

is.pao(saxa)

names(saxa)
class(saxa)

saxa$unitcov
saxa$survcov

mod1_saxa<-occMod(model=list(psi~1,p~1),data=saxa,type="so")
mod2_saxa<-occMod(model=list(psi~Lat,p~1),data=saxa,type="so")
mod3_saxa<-occMod(model=list(psi~Long,p~1),data=saxa,type="so")
mod4_saxa<-occMod(model=list(psi~Lat+Long,p~1),data=saxa,type="so")
mod5_saxa<-occMod(model=list(psi~Hab,p~1),data=saxa,type="so")
mod6_saxa<-occMod(model=list(psi~Hab+Depth,p~1),data=saxa,type="so")
mod7_saxa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=saxa,type="so")
mod8_saxa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=saxa,type="so")
mod9_saxa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=saxa,type="so")
mod10_saxa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=saxa,type="so")
mod11_saxa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=saxa,type="so")
mod12_saxa<-occMod(model=list(psi~1,p~Effort),data=saxa,type="so")
mod13_saxa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=saxa,type="so")
mod14_saxa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=saxa,type="so")
mod15_saxa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=saxa,type="so")
mod16_saxa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=saxa,type="so")
mod17_saxa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=saxa,type="so")
mod18_saxa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=saxa,type="so")
mod19_saxa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=saxa,type="so")
mod20_saxa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=saxa,type="so")

saxa_models<-list(mod1_saxa,mod2_saxa,mod3_saxa,mod4_saxa,mod5_saxa,mod6_saxa,mod7_saxa,mod8_saxa,mod9_saxa,mod10_saxa,mod11_saxa,mod12_saxa,mod13_saxa,mod14_saxa,mod15_saxa,mod16_saxa,mod17_saxa,mod18_saxa,mod19_saxa,mod20_saxa)
saxa_results<-createAicTable(saxa_models)
summary(saxa_results)
capture.output(saxa_results,file="mhi_saxa.txt")

write.table((saxa_results[["table"]]),file = "mhi_saxa_AICTable.csv",sep = ",")

saxa.psi.ma<-modAvg(aic.tab=saxa_results,param="psi",index = 1:nrow(saxa_results$table),conf = 0.95,predict = F,global_mhi)
saxa.p.ma<-modAvg(aic.tab=saxa_results,param="p",index = 1:nrow(saxa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(saxa.psi.ma,file="mhi_saxa_psi.csv",sep=",")
write.table(saxa.p.ma,file="mhi_saxa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCCA")
getwd()

scca_count<-read.csv("SCCA_count.csv")

scca_count<-data.frame(scca_count,row.names = 1)

scca<-createPao(data=scca_count,unitcov=hab,survcov=obs)

is.pao(scca)

names(scca)
class(scca)

scca$unitcov
scca$survcov

mod1_scca<-occMod(model=list(psi~1,p~1),data=scca,type="so")
mod2_scca<-occMod(model=list(psi~Lat,p~1),data=scca,type="so")
mod3_scca<-occMod(model=list(psi~Long,p~1),data=scca,type="so")
mod4_scca<-occMod(model=list(psi~Lat+Long,p~1),data=scca,type="so")
mod5_scca<-occMod(model=list(psi~Hab,p~1),data=scca,type="so")
mod6_scca<-occMod(model=list(psi~Hab+Depth,p~1),data=scca,type="so")
mod7_scca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scca,type="so")
mod8_scca<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scca,type="so")
mod9_scca<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scca,type="so")
mod10_scca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scca,type="so")
mod11_scca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scca,type="so")
mod12_scca<-occMod(model=list(psi~1,p~Effort),data=scca,type="so")
mod13_scca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scca,type="so")
mod14_scca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scca,type="so")
mod15_scca<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scca,type="so")
mod16_scca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scca,type="so")
mod17_scca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scca,type="so")
mod18_scca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scca,type="so")
mod19_scca<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scca,type="so")
mod20_scca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scca,type="so")

scca_models<-list(mod1_scca,mod2_scca,mod3_scca,mod4_scca,mod5_scca,mod6_scca,mod7_scca,mod8_scca,mod9_scca,mod10_scca,mod11_scca,mod12_scca,mod13_scca,mod14_scca,mod15_scca,mod16_scca,mod17_scca,mod18_scca,mod19_scca,mod20_scca)
scca_results<-createAicTable(scca_models)
summary(scca_results)
capture.output(scca_results,file="mhi_scca.txt")

write.table((scca_results[["table"]]),file = "mhi_scca_AICTable.csv",sep = ",")

scca.psi.ma<-modAvg(aic.tab=scca_results,param="psi",index = 1:nrow(scca_results$table),conf = 0.95,predict = F,global_mhi)
scca.p.ma<-modAvg(aic.tab=scca_results,param="p",index = 1:nrow(scca_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scca.psi.ma,file="mhi_scca_psi.csv",sep=",")
write.table(scca.p.ma,file="mhi_scca_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCDI")
getwd()

scdi_count<-read.csv("SCDI_count.csv")

scdi_count<-data.frame(scdi_count,row.names = 1)

scdi<-createPao(data=scdi_count,unitcov=hab,survcov=obs)

is.pao(scdi)

names(scdi)
class(scdi)

scdi$unitcov
scdi$survcov

mod1_scdi<-occMod(model=list(psi~1,p~1),data=scdi,type="so")
mod2_scdi<-occMod(model=list(psi~Lat,p~1),data=scdi,type="so")
mod3_scdi<-occMod(model=list(psi~Long,p~1),data=scdi,type="so")
mod4_scdi<-occMod(model=list(psi~Lat+Long,p~1),data=scdi,type="so")
mod5_scdi<-occMod(model=list(psi~Hab,p~1),data=scdi,type="so")
mod6_scdi<-occMod(model=list(psi~Hab+Depth,p~1),data=scdi,type="so")
mod7_scdi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scdi,type="so")
mod8_scdi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scdi,type="so")
mod9_scdi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scdi,type="so")
mod10_scdi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scdi,type="so")
mod11_scdi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scdi,type="so")
mod12_scdi<-occMod(model=list(psi~1,p~Effort),data=scdi,type="so")
mod13_scdi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scdi,type="so")
mod14_scdi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scdi,type="so")
mod15_scdi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scdi,type="so")
mod16_scdi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scdi,type="so")
mod17_scdi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scdi,type="so")
mod18_scdi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scdi,type="so")
mod19_scdi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scdi,type="so")
mod20_scdi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scdi,type="so")

scdi_models<-list(mod1_scdi,mod2_scdi,mod3_scdi,mod4_scdi,mod5_scdi,mod6_scdi,mod7_scdi,mod8_scdi,mod9_scdi,mod10_scdi,mod11_scdi,mod12_scdi,mod13_scdi,mod14_scdi,mod15_scdi,mod16_scdi,mod17_scdi,mod18_scdi,mod19_scdi,mod20_scdi)
scdi_results<-createAicTable(scdi_models)
summary(scdi_results)
capture.output(scdi_results,file="mhi_scdi.txt")

write.table((scdi_results[["table"]]),file = "mhi_scdi_AICTable.csv",sep = ",")

scdi.psi.ma<-modAvg(aic.tab=scdi_results,param="psi",index = 1:nrow(scdi_results$table),conf = 0.95,predict = F,global_mhi)
scdi.p.ma<-modAvg(aic.tab=scdi_results,param="p",index = 1:nrow(scdi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scdi.psi.ma,file="mhi_scdi_psi.csv",sep=",")
write.table(scdi.p.ma,file="mhi_scdi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCDU")
getwd()

scdu_count<-read.csv("SCDU_count.csv")

scdu_count<-data.frame(scdu_count,row.names = 1)

scdu<-createPao(data=scdu_count,unitcov=hab,survcov=obs)

is.pao(scdu)

names(scdu)
class(scdu)

scdu$unitcov
scdu$survcov

mod1_scdu<-occMod(model=list(psi~1,p~1),data=scdu,type="so")
mod2_scdu<-occMod(model=list(psi~Lat,p~1),data=scdu,type="so")
mod3_scdu<-occMod(model=list(psi~Long,p~1),data=scdu,type="so")
mod4_scdu<-occMod(model=list(psi~Lat+Long,p~1),data=scdu,type="so")
mod5_scdu<-occMod(model=list(psi~Hab,p~1),data=scdu,type="so")
mod6_scdu<-occMod(model=list(psi~Hab+Depth,p~1),data=scdu,type="so")
mod7_scdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scdu,type="so")
mod8_scdu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scdu,type="so")
mod9_scdu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scdu,type="so")
mod10_scdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scdu,type="so")
mod11_scdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scdu,type="so")
mod12_scdu<-occMod(model=list(psi~1,p~Effort),data=scdu,type="so")
mod13_scdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scdu,type="so")
mod14_scdu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scdu,type="so")
mod15_scdu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scdu,type="so")
mod16_scdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scdu,type="so")
mod17_scdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scdu,type="so")
mod18_scdu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scdu,type="so")
mod19_scdu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scdu,type="so")
mod20_scdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scdu,type="so")

scdu_models<-list(mod1_scdu,mod2_scdu,mod3_scdu,mod4_scdu,mod5_scdu,mod6_scdu,mod7_scdu,mod8_scdu,mod9_scdu,mod10_scdu,mod11_scdu,mod12_scdu,mod13_scdu,mod14_scdu,mod15_scdu,mod16_scdu,mod17_scdu,mod18_scdu,mod19_scdu,mod20_scdu)
scdu_results<-createAicTable(scdu_models)
summary(scdu_results)
capture.output(scdu_results,file="mhi_scdu.txt")

write.table((scdu_results[["table"]]),file = "mhi_scdu_AICTable.csv",sep = ",")

scdu.psi.ma<-modAvg(aic.tab=scdu_results,param="psi",index = 1:nrow(scdu_results$table),conf = 0.95,predict = F,global_mhi)
scdu.p.ma<-modAvg(aic.tab=scdu_results,param="p",index = 1:nrow(scdu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scdu.psi.ma,file="mhi_scdu_psi.csv",sep=",")
write.table(scdu.p.ma,file="mhi_scdu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCLY")
getwd()

scly_count<-read.csv("SCLY_count.csv")

scly_count<-data.frame(scly_count,row.names = 1)

scly<-createPao(data=scly_count,unitcov=hab,survcov=obs)

is.pao(scly)

names(scly)
class(scly)

scly$unitcov
scly$survcov

mod1_scly<-occMod(model=list(psi~1,p~1),data=scly,type="so")
mod2_scly<-occMod(model=list(psi~Lat,p~1),data=scly,type="so")
mod3_scly<-occMod(model=list(psi~Long,p~1),data=scly,type="so")
mod4_scly<-occMod(model=list(psi~Lat+Long,p~1),data=scly,type="so")
mod5_scly<-occMod(model=list(psi~Hab,p~1),data=scly,type="so")
mod6_scly<-occMod(model=list(psi~Hab+Depth,p~1),data=scly,type="so")
mod7_scly<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scly,type="so")
mod8_scly<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scly,type="so")
mod9_scly<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scly,type="so")
mod10_scly<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scly,type="so")
mod11_scly<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scly,type="so")
mod12_scly<-occMod(model=list(psi~1,p~Effort),data=scly,type="so")
mod13_scly<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scly,type="so")
mod14_scly<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scly,type="so")
mod15_scly<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scly,type="so")
mod16_scly<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scly,type="so")
mod17_scly<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scly,type="so")
mod18_scly<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scly,type="so")
mod19_scly<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scly,type="so")
mod20_scly<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scly,type="so")

scly_models<-list(mod1_scly,mod2_scly,mod3_scly,mod4_scly,mod5_scly,mod6_scly,mod7_scly,mod8_scly,mod9_scly,mod10_scly,mod11_scly,mod12_scly,mod13_scly,mod14_scly,mod15_scly,mod16_scly,mod17_scly,mod18_scly,mod19_scly,mod20_scly)
scly_results<-createAicTable(scly_models)
summary(scly_results)
capture.output(scly_results,file="mhi_scly.txt")

write.table((scly_results[["table"]]),file = "mhi_scly_AICTable.csv",sep = ",")

scly.psi.ma<-modAvg(aic.tab=scly_results,param="psi",index = 1:nrow(scly_results$table),conf = 0.95,predict = F,global_mhi)
scly.p.ma<-modAvg(aic.tab=scly_results,param="p",index = 1:nrow(scly_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scly.psi.ma,file="mhi_scly_psi.csv",sep=",")
write.table(scly.p.ma,file="mhi_scly_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCPP")
getwd()

scpp_count<-read.csv("SCPP_count.csv")

scpp_count<-data.frame(scpp_count,row.names = 1)

scpp<-createPao(data=scpp_count,unitcov=hab,survcov=obs)

is.pao(scpp)

names(scpp)
class(scpp)

scpp$unitcov
scpp$survcov

mod1_scpp<-occMod(model=list(psi~1,p~1),data=scpp,type="so")
mod2_scpp<-occMod(model=list(psi~Lat,p~1),data=scpp,type="so")
mod3_scpp<-occMod(model=list(psi~Long,p~1),data=scpp,type="so")
mod4_scpp<-occMod(model=list(psi~Lat+Long,p~1),data=scpp,type="so")
mod5_scpp<-occMod(model=list(psi~Hab,p~1),data=scpp,type="so")
mod6_scpp<-occMod(model=list(psi~Hab+Depth,p~1),data=scpp,type="so")
mod7_scpp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scpp,type="so")
mod8_scpp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scpp,type="so")
mod9_scpp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scpp,type="so")
mod10_scpp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scpp,type="so")
mod11_scpp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scpp,type="so")
mod12_scpp<-occMod(model=list(psi~1,p~Effort),data=scpp,type="so")
mod13_scpp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scpp,type="so")
mod14_scpp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scpp,type="so")
mod15_scpp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scpp,type="so")
mod16_scpp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scpp,type="so")
mod17_scpp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scpp,type="so")
mod18_scpp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scpp,type="so")
mod19_scpp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scpp,type="so")
mod20_scpp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scpp,type="so")

scpp_models<-list(mod1_scpp,mod2_scpp,mod3_scpp,mod4_scpp,mod5_scpp,mod6_scpp,mod7_scpp,mod8_scpp,mod9_scpp,mod10_scpp,mod11_scpp,mod12_scpp,mod13_scpp,mod14_scpp,mod15_scpp,mod16_scpp,mod17_scpp,mod18_scpp,mod19_scpp,mod20_scpp)
scpp_results<-createAicTable(scpp_models)
summary(scpp_results)
capture.output(scpp_results,file="mhi_scpp.txt")

write.table((scpp_results[["table"]]),file = "mhi_scpp_AICTable.csv",sep = ",")

scpp.psi.ma<-modAvg(aic.tab=scpp_results,param="psi",index = 1:nrow(scpp_results$table),conf = 0.95,predict = F,global_mhi)
scpp.p.ma<-modAvg(aic.tab=scpp_results,param="p",index = 1:nrow(scpp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scpp.psi.ma,file="mhi_scpp_psi.csv",sep=",")
write.table(scpp.p.ma,file="mhi_scpp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCPS")
getwd()

scps_count<-read.csv("SCPS_count.csv")

scps_count<-data.frame(scps_count,row.names = 1)

scps<-createPao(data=scps_count,unitcov=hab,survcov=obs)

is.pao(scps)

names(scps)
class(scps)

scps$unitcov
scps$survcov

mod1_scps<-occMod(model=list(psi~1,p~1),data=scps,type="so")
mod2_scps<-occMod(model=list(psi~Lat,p~1),data=scps,type="so")
mod3_scps<-occMod(model=list(psi~Long,p~1),data=scps,type="so")
mod4_scps<-occMod(model=list(psi~Lat+Long,p~1),data=scps,type="so")
mod5_scps<-occMod(model=list(psi~Hab,p~1),data=scps,type="so")
mod6_scps<-occMod(model=list(psi~Hab+Depth,p~1),data=scps,type="so")
mod7_scps<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scps,type="so")
mod8_scps<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scps,type="so")
mod9_scps<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scps,type="so")
mod10_scps<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scps,type="so")
mod11_scps<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scps,type="so")
mod12_scps<-occMod(model=list(psi~1,p~Effort),data=scps,type="so")
mod13_scps<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scps,type="so")
mod14_scps<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scps,type="so")
mod15_scps<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scps,type="so")
mod16_scps<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scps,type="so")
mod17_scps<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scps,type="so")
mod18_scps<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scps,type="so")
mod19_scps<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scps,type="so")
mod20_scps<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scps,type="so")

scps_models<-list(mod1_scps,mod2_scps,mod3_scps,mod4_scps,mod5_scps,mod6_scps,mod7_scps,mod8_scps,mod9_scps,mod10_scps,mod11_scps,mod12_scps,mod13_scps,mod14_scps,mod15_scps,mod16_scps,mod17_scps,mod18_scps,mod19_scps,mod20_scps)
scps_results<-createAicTable(scps_models)
summary(scps_results)
capture.output(scps_results,file="mhi_scps.txt")

write.table((scps_results[["table"]]),file = "mhi_scps_AICTable.csv",sep = ",")

scps.psi.ma<-modAvg(aic.tab=scps_results,param="psi",index = 1:nrow(scps_results$table),conf = 0.95,predict = F,global_mhi)
scps.p.ma<-modAvg(aic.tab=scps_results,param="p",index = 1:nrow(scps_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scps.psi.ma,file="mhi_scps_psi.csv",sep=",")
write.table(scps.p.ma,file="mhi_scps_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCRU")
getwd()

scru_count<-read.csv("SCRU_count.csv")

scru_count<-data.frame(scru_count,row.names = 1)

scru<-createPao(data=scru_count,unitcov=hab,survcov=obs)

is.pao(scru)

names(scru)
class(scru)

scru$unitcov
scru$survcov

mod1_scru<-occMod(model=list(psi~1,p~1),data=scru,type="so")
mod2_scru<-occMod(model=list(psi~Lat,p~1),data=scru,type="so")
mod3_scru<-occMod(model=list(psi~Long,p~1),data=scru,type="so")
mod4_scru<-occMod(model=list(psi~Lat+Long,p~1),data=scru,type="so")
mod5_scru<-occMod(model=list(psi~Hab,p~1),data=scru,type="so")
mod6_scru<-occMod(model=list(psi~Hab+Depth,p~1),data=scru,type="so")
mod7_scru<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scru,type="so")
mod8_scru<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scru,type="so")
mod9_scru<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scru,type="so")
mod10_scru<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scru,type="so")
mod11_scru<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scru,type="so")
mod12_scru<-occMod(model=list(psi~1,p~Effort),data=scru,type="so")
mod13_scru<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scru,type="so")
mod14_scru<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scru,type="so")
mod15_scru<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scru,type="so")
mod16_scru<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scru,type="so")
mod17_scru<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scru,type="so")
mod18_scru<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scru,type="so")
mod19_scru<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scru,type="so")
mod20_scru<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scru,type="so")

scru_models<-list(mod1_scru,mod2_scru,mod3_scru,mod4_scru,mod5_scru,mod6_scru,mod7_scru,mod8_scru,mod9_scru,mod10_scru,mod11_scru,mod12_scru,mod13_scru,mod14_scru,mod15_scru,mod16_scru,mod17_scru,mod18_scru,mod19_scru,mod20_scru)
scru_results<-createAicTable(scru_models)
summary(scru_results)
capture.output(scru_results,file="mhi_scru.txt")

write.table((scru_results[["table"]]),file = "mhi_scru_AICTable.csv",sep = ",")

scru.psi.ma<-modAvg(aic.tab=scru_results,param="psi",index = 1:nrow(scru_results$table),conf = 0.95,predict = F,global_mhi)
scru.p.ma<-modAvg(aic.tab=scru_results,param="p",index = 1:nrow(scru_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scru.psi.ma,file="mhi_scru_psi.csv",sep=",")
write.table(scru.p.ma,file="mhi_scru_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCSP")
getwd()

scsp_count<-read.csv("SCSP_count.csv")

scsp_count<-data.frame(scsp_count,row.names = 1)

scsp<-createPao(data=scsp_count,unitcov=hab,survcov=obs)

is.pao(scsp)

names(scsp)
class(scsp)

scsp$unitcov
scsp$survcov

mod1_scsp<-occMod(model=list(psi~1,p~1),data=scsp,type="so")
mod2_scsp<-occMod(model=list(psi~Lat,p~1),data=scsp,type="so")
mod3_scsp<-occMod(model=list(psi~Long,p~1),data=scsp,type="so")
mod4_scsp<-occMod(model=list(psi~Lat+Long,p~1),data=scsp,type="so")
mod5_scsp<-occMod(model=list(psi~Hab,p~1),data=scsp,type="so")
mod6_scsp<-occMod(model=list(psi~Hab+Depth,p~1),data=scsp,type="so")
mod7_scsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scsp,type="so")
mod8_scsp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scsp,type="so")
mod9_scsp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scsp,type="so")
mod10_scsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scsp,type="so")
mod11_scsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scsp,type="so")
mod12_scsp<-occMod(model=list(psi~1,p~Effort),data=scsp,type="so")
mod13_scsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scsp,type="so")
mod14_scsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scsp,type="so")
mod15_scsp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scsp,type="so")
mod16_scsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scsp,type="so")
mod17_scsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scsp,type="so")
mod18_scsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scsp,type="so")
mod19_scsp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scsp,type="so")
mod20_scsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scsp,type="so")

scsp_models<-list(mod1_scsp,mod2_scsp,mod3_scsp,mod4_scsp,mod5_scsp,mod6_scsp,mod7_scsp,mod8_scsp,mod9_scsp,mod10_scsp,mod11_scsp,mod12_scsp,mod13_scsp,mod14_scsp,mod15_scsp,mod16_scsp,mod17_scsp,mod18_scsp,mod19_scsp,mod20_scsp)
scsp_results<-createAicTable(scsp_models)
summary(scsp_results)
capture.output(scsp_results,file="mhi_scsp.txt")

write.table((scsp_results[["table"]]),file = "mhi_scsp_AICTable.csv",sep = ",")

scsp.psi.ma<-modAvg(aic.tab=scsp_results,param="psi",index = 1:nrow(scsp_results$table),conf = 0.95,predict = F,global_mhi)
scsp.p.ma<-modAvg(aic.tab=scsp_results,param="p",index = 1:nrow(scsp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scsp.psi.ma,file="mhi_scsp_psi.csv",sep=",")
write.table(scsp.p.ma,file="mhi_scsp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SCTI")
getwd()

scti_count<-read.csv("SCTI_count.csv")

scti_count<-data.frame(scti_count,row.names = 1)

scti<-createPao(data=scti_count,unitcov=hab,survcov=obs)

is.pao(scti)

names(scti)
class(scti)

scti$unitcov
scti$survcov

mod1_scti<-occMod(model=list(psi~1,p~1),data=scti,type="so")
mod2_scti<-occMod(model=list(psi~Lat,p~1),data=scti,type="so")
mod3_scti<-occMod(model=list(psi~Long,p~1),data=scti,type="so")
mod4_scti<-occMod(model=list(psi~Lat+Long,p~1),data=scti,type="so")
mod5_scti<-occMod(model=list(psi~Hab,p~1),data=scti,type="so")
mod6_scti<-occMod(model=list(psi~Hab+Depth,p~1),data=scti,type="so")
mod7_scti<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=scti,type="so")
mod8_scti<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=scti,type="so")
mod9_scti<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=scti,type="so")
mod10_scti<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scti,type="so")
mod11_scti<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scti,type="so")
mod12_scti<-occMod(model=list(psi~1,p~Effort),data=scti,type="so")
mod13_scti<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scti,type="so")
mod14_scti<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=scti,type="so")
mod15_scti<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=scti,type="so")
mod16_scti<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=scti,type="so")
mod17_scti<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=scti,type="so")
mod18_scti<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=scti,type="so")
mod19_scti<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=scti,type="so")
mod20_scti<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=scti,type="so")

scti_models<-list(mod1_scti,mod2_scti,mod3_scti,mod4_scti,mod5_scti,mod6_scti,mod7_scti,mod8_scti,mod9_scti,mod10_scti,mod11_scti,mod12_scti,mod13_scti,mod14_scti,mod15_scti,mod16_scti,mod17_scti,mod18_scti,mod19_scti,mod20_scti)
scti_results<-createAicTable(scti_models)
summary(scti_results)
capture.output(scti_results,file="mhi_scti.txt")

write.table((scti_results[["table"]]),file = "mhi_scti_AICTable.csv",sep = ",")

scti.psi.ma<-modAvg(aic.tab=scti_results,param="psi",index = 1:nrow(scti_results$table),conf = 0.95,predict = F,global_mhi)
scti.p.ma<-modAvg(aic.tab=scti_results,param="p",index = 1:nrow(scti_results$table),conf = 0.95,predict = F,global_mhi)

write.table(scti.psi.ma,file="mhi_scti_psi.csv",sep=",")
write.table(scti.p.ma,file="mhi_scti_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SEBA")
getwd()

seba_count<-read.csv("SEBA_count.csv")

seba_count<-data.frame(seba_count,row.names = 1)

seba<-createPao(data=seba_count,unitcov=hab,survcov=obs)

is.pao(seba)

names(seba)
class(seba)

seba$unitcov
seba$survcov

mod1_seba<-occMod(model=list(psi~1,p~1),data=seba,type="so")
mod2_seba<-occMod(model=list(psi~Lat,p~1),data=seba,type="so")
mod3_seba<-occMod(model=list(psi~Long,p~1),data=seba,type="so")
mod4_seba<-occMod(model=list(psi~Lat+Long,p~1),data=seba,type="so")
mod5_seba<-occMod(model=list(psi~Hab,p~1),data=seba,type="so")
mod6_seba<-occMod(model=list(psi~Hab+Depth,p~1),data=seba,type="so")
mod7_seba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=seba,type="so")
mod8_seba<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=seba,type="so")
mod9_seba<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=seba,type="so")
mod10_seba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=seba,type="so")
mod11_seba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=seba,type="so")
mod12_seba<-occMod(model=list(psi~1,p~Effort),data=seba,type="so")
mod13_seba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=seba,type="so")
mod14_seba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=seba,type="so")
mod15_seba<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=seba,type="so")
mod16_seba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=seba,type="so")
mod17_seba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=seba,type="so")
mod18_seba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=seba,type="so")
mod19_seba<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=seba,type="so")
mod20_seba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=seba,type="so")

seba_models<-list(mod1_seba,mod2_seba,mod3_seba,mod4_seba,mod5_seba,mod6_seba,mod7_seba,mod8_seba,mod9_seba,mod10_seba,mod11_seba,mod12_seba,mod13_seba,mod14_seba,mod15_seba,mod16_seba,mod17_seba,mod18_seba,mod19_seba,mod20_seba)
seba_results<-createAicTable(seba_models)
summary(seba_results)
capture.output(seba_results,file="mhi_seba.txt")

write.table((seba_results[["table"]]),file = "mhi_seba_AICTable.csv",sep = ",")

seba.psi.ma<-modAvg(aic.tab=seba_results,param="psi",index = 1:nrow(seba_results$table),conf = 0.95,predict = F,global_mhi)
seba.p.ma<-modAvg(aic.tab=seba_results,param="p",index = 1:nrow(seba_results$table),conf = 0.95,predict = F,global_mhi)

write.table(seba.psi.ma,file="mhi_seba_psi.csv",sep=",")
write.table(seba.p.ma,file="mhi_seba_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SECO")
getwd()

seco_count<-read.csv("SECO_count.csv")

seco_count<-data.frame(seco_count,row.names = 1)

seco<-createPao(data=seco_count,unitcov=hab,survcov=obs)

is.pao(seco)

names(seco)
class(seco)

seco$unitcov
seco$survcov

mod1_seco<-occMod(model=list(psi~1,p~1),data=seco,type="so")
mod2_seco<-occMod(model=list(psi~Lat,p~1),data=seco,type="so")
mod3_seco<-occMod(model=list(psi~Long,p~1),data=seco,type="so")
mod4_seco<-occMod(model=list(psi~Lat+Long,p~1),data=seco,type="so")
mod5_seco<-occMod(model=list(psi~Hab,p~1),data=seco,type="so")
mod6_seco<-occMod(model=list(psi~Hab+Depth,p~1),data=seco,type="so")
mod7_seco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=seco,type="so")
mod8_seco<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=seco,type="so")
mod9_seco<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=seco,type="so")
mod10_seco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=seco,type="so")
mod11_seco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=seco,type="so")
mod12_seco<-occMod(model=list(psi~1,p~Effort),data=seco,type="so")
mod13_seco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=seco,type="so")
mod14_seco<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=seco,type="so")
mod15_seco<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=seco,type="so")
mod16_seco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=seco,type="so")
mod17_seco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=seco,type="so")
mod18_seco<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=seco,type="so")
mod19_seco<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=seco,type="so")
mod20_seco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=seco,type="so")

seco_models<-list(mod1_seco,mod2_seco,mod3_seco,mod4_seco,mod5_seco,mod6_seco,mod7_seco,mod8_seco,mod9_seco,mod10_seco,mod11_seco,mod12_seco,mod13_seco,mod14_seco,mod15_seco,mod16_seco,mod17_seco,mod18_seco,mod19_seco,mod20_seco)
seco_results<-createAicTable(seco_models)
summary(seco_results)
capture.output(seco_results,file="mhi_seco.txt")

write.table((seco_results[["table"]]),file = "mhi_seco_AICTable.csv",sep = ",")

seco.psi.ma<-modAvg(aic.tab=seco_results,param="psi",index = 1:nrow(seco_results$table),conf = 0.95,predict = F,global_mhi)
seco.p.ma<-modAvg(aic.tab=seco_results,param="p",index = 1:nrow(seco_results$table),conf = 0.95,predict = F,global_mhi)

write.table(seco.psi.ma,file="mhi_seco_psi.csv",sep=",")
write.table(seco.p.ma,file="mhi_seco_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SECR")
getwd()

secr_count<-read.csv("SECR_count.csv")

secr_count<-data.frame(secr_count,row.names = 1)

secr<-createPao(data=secr_count,unitcov=hab,survcov=obs)

is.pao(secr)

names(secr)
class(secr)

secr$unitcov
secr$survcov

mod1_secr<-occMod(model=list(psi~1,p~1),data=secr,type="so")
mod2_secr<-occMod(model=list(psi~Lat,p~1),data=secr,type="so")
mod3_secr<-occMod(model=list(psi~Long,p~1),data=secr,type="so")
mod4_secr<-occMod(model=list(psi~Lat+Long,p~1),data=secr,type="so")
mod5_secr<-occMod(model=list(psi~Hab,p~1),data=secr,type="so")
mod6_secr<-occMod(model=list(psi~Hab+Depth,p~1),data=secr,type="so")
mod7_secr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=secr,type="so")
mod8_secr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=secr,type="so")
mod9_secr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=secr,type="so")
mod10_secr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=secr,type="so")
mod11_secr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=secr,type="so")
mod12_secr<-occMod(model=list(psi~1,p~Effort),data=secr,type="so")
mod13_secr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=secr,type="so")
mod14_secr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=secr,type="so")
mod15_secr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=secr,type="so")
mod16_secr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=secr,type="so")
mod17_secr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=secr,type="so")
mod18_secr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=secr,type="so")
mod19_secr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=secr,type="so")
mod20_secr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=secr,type="so")

secr_models<-list(mod1_secr,mod2_secr,mod3_secr,mod4_secr,mod5_secr,mod6_secr,mod7_secr,mod8_secr,mod9_secr,mod10_secr,mod11_secr,mod12_secr,mod13_secr,mod14_secr,mod15_secr,mod16_secr,mod17_secr,mod18_secr,mod19_secr,mod20_secr)
secr_results<-createAicTable(secr_models)
summary(secr_results)
capture.output(secr_results,file="mhi_secr.txt")

write.table((secr_results[["table"]]),file = "mhi_secr_AICTable.csv",sep = ",")

secr.psi.ma<-modAvg(aic.tab=secr_results,param="psi",index = 1:nrow(secr_results$table),conf = 0.95,predict = F,global_mhi)
secr.p.ma<-modAvg(aic.tab=secr_results,param="p",index = 1:nrow(secr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(secr.psi.ma,file="mhi_secr_psi.csv",sep=",")
write.table(secr.p.ma,file="mhi_secr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SEDU")
getwd()

sedu_count<-read.csv("SEDU_count.csv")

sedu_count<-data.frame(sedu_count,row.names = 1)

sedu<-createPao(data=sedu_count,unitcov=hab,survcov=obs)

is.pao(sedu)

names(sedu)
class(sedu)

sedu$unitcov
sedu$survcov

mod1_sedu<-occMod(model=list(psi~1,p~1),data=sedu,type="so")
mod2_sedu<-occMod(model=list(psi~Lat,p~1),data=sedu,type="so")
mod3_sedu<-occMod(model=list(psi~Long,p~1),data=sedu,type="so")
mod4_sedu<-occMod(model=list(psi~Lat+Long,p~1),data=sedu,type="so")
mod5_sedu<-occMod(model=list(psi~Hab,p~1),data=sedu,type="so")
mod6_sedu<-occMod(model=list(psi~Hab+Depth,p~1),data=sedu,type="so")
mod7_sedu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sedu,type="so")
mod8_sedu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sedu,type="so")
mod9_sedu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sedu,type="so")
mod10_sedu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sedu,type="so")
mod11_sedu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sedu,type="so")
mod12_sedu<-occMod(model=list(psi~1,p~Effort),data=sedu,type="so")
mod13_sedu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sedu,type="so")
mod14_sedu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sedu,type="so")
mod15_sedu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sedu,type="so")
mod16_sedu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sedu,type="so")
mod17_sedu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sedu,type="so")
mod18_sedu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sedu,type="so")
mod19_sedu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sedu,type="so")
mod20_sedu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sedu,type="so")

sedu_models<-list(mod1_sedu,mod2_sedu,mod3_sedu,mod4_sedu,mod5_sedu,mod6_sedu,mod7_sedu,mod8_sedu,mod9_sedu,mod10_sedu,mod11_sedu,mod12_sedu,mod13_sedu,mod14_sedu,mod15_sedu,mod16_sedu,mod17_sedu,mod18_sedu,mod19_sedu,mod20_sedu)
sedu_results<-createAicTable(sedu_models)
summary(sedu_results)
capture.output(sedu_results,file="mhi_sedu.txt")

write.table((sedu_results[["table"]]),file = "mhi_sedu_AICTable.csv",sep = ",")

sedu.psi.ma<-modAvg(aic.tab=sedu_results,param="psi",index = 1:nrow(sedu_results$table),conf = 0.95,predict = F,global_mhi)
sedu.p.ma<-modAvg(aic.tab=sedu_results,param="p",index = 1:nrow(sedu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sedu.psi.ma,file="mhi_sedu_psi.csv",sep=",")
write.table(sedu.p.ma,file="mhi_sedu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SNDP")
getwd()

sndp_count<-read.csv("SNDP_count.csv")

sndp_count<-data.frame(sndp_count,row.names = 1)

sndp<-createPao(data=sndp_count,unitcov=hab,survcov=obs)

is.pao(sndp)

names(sndp)
class(sndp)

sndp$unitcov
sndp$survcov

mod1_sndp<-occMod(model=list(psi~1,p~1),data=sndp,type="so")
mod2_sndp<-occMod(model=list(psi~Lat,p~1),data=sndp,type="so")
mod3_sndp<-occMod(model=list(psi~Long,p~1),data=sndp,type="so")
mod4_sndp<-occMod(model=list(psi~Lat+Long,p~1),data=sndp,type="so")
mod5_sndp<-occMod(model=list(psi~Hab,p~1),data=sndp,type="so")
mod6_sndp<-occMod(model=list(psi~Hab+Depth,p~1),data=sndp,type="so")
mod7_sndp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sndp,type="so")
mod8_sndp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sndp,type="so")
mod9_sndp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sndp,type="so")
mod10_sndp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sndp,type="so")
mod11_sndp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sndp,type="so")
mod12_sndp<-occMod(model=list(psi~1,p~Effort),data=sndp,type="so")
mod13_sndp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sndp,type="so")
mod14_sndp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sndp,type="so")
mod15_sndp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sndp,type="so")
mod16_sndp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sndp,type="so")
mod17_sndp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sndp,type="so")
mod18_sndp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sndp,type="so")
mod19_sndp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sndp,type="so")
mod20_sndp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sndp,type="so")

sndp_models<-list(mod1_sndp,mod2_sndp,mod3_sndp,mod4_sndp,mod5_sndp,mod6_sndp,mod7_sndp,mod8_sndp,mod9_sndp,mod10_sndp,mod11_sndp,mod12_sndp,mod13_sndp,mod14_sndp,mod15_sndp,mod16_sndp,mod17_sndp,mod18_sndp,mod19_sndp,mod20_sndp)
sndp_results<-createAicTable(sndp_models)
summary(sndp_results)
capture.output(sndp_results,file="mhi_sndp.txt")

write.table((sndp_results[["table"]]),file = "mhi_sndp_AICTable.csv",sep = ",")

sndp.psi.ma<-modAvg(aic.tab=sndp_results,param="psi",index = 1:nrow(sndp_results$table),conf = 0.95,predict = F,global_mhi)
sndp.p.ma<-modAvg(aic.tab=sndp_results,param="p",index = 1:nrow(sndp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sndp.psi.ma,file="mhi_sndp_psi.csv",sep=",")
write.table(sndp.p.ma,file="mhi_sndp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SPBA")
getwd()

spba_count<-read.csv("SPBA_count.csv")

spba_count<-data.frame(spba_count,row.names = 1)

spba<-createPao(data=spba_count,unitcov=hab,survcov=obs)

is.pao(spba)

names(spba)
class(spba)

spba$unitcov
spba$survcov

mod1_spba<-occMod(model=list(psi~1,p~1),data=spba,type="so")
mod2_spba<-occMod(model=list(psi~Lat,p~1),data=spba,type="so")
mod3_spba<-occMod(model=list(psi~Long,p~1),data=spba,type="so")
mod4_spba<-occMod(model=list(psi~Lat+Long,p~1),data=spba,type="so")
mod5_spba<-occMod(model=list(psi~Hab,p~1),data=spba,type="so")
mod6_spba<-occMod(model=list(psi~Hab+Depth,p~1),data=spba,type="so")
mod7_spba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=spba,type="so")
mod8_spba<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=spba,type="so")
mod9_spba<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=spba,type="so")
mod10_spba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=spba,type="so")
mod11_spba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=spba,type="so")
mod12_spba<-occMod(model=list(psi~1,p~Effort),data=spba,type="so")
mod13_spba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=spba,type="so")
mod14_spba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=spba,type="so")
mod15_spba<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=spba,type="so")
mod16_spba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=spba,type="so")
mod17_spba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=spba,type="so")
mod18_spba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=spba,type="so")
mod19_spba<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=spba,type="so")
mod20_spba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=spba,type="so")

spba_models<-list(mod1_spba,mod2_spba,mod3_spba,mod4_spba,mod5_spba,mod6_spba,mod7_spba,mod8_spba,mod9_spba,mod10_spba,mod11_spba,mod12_spba,mod13_spba,mod14_spba,mod15_spba,mod16_spba,mod17_spba,mod18_spba,mod19_spba,mod20_spba)
spba_results<-createAicTable(spba_models)
summary(spba_results)
capture.output(spba_results,file="mhi_spba.txt")

write.table((spba_results[["table"]]),file = "mhi_spba_AICTable.csv",sep = ",")

spba.psi.ma<-modAvg(aic.tab=spba_results,param="psi",index = 1:nrow(spba_results$table),conf = 0.95,predict = F,global_mhi)
spba.p.ma<-modAvg(aic.tab=spba_results,param="p",index = 1:nrow(spba_results$table),conf = 0.95,predict = F,global_mhi)

write.table(spba.psi.ma,file="mhi_spba_psi.csv",sep=",")
write.table(spba.p.ma,file="mhi_spba_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SPHE")
getwd()

sphe_count<-read.csv("SPHE_count.csv")

sphe_count<-data.frame(sphe_count,row.names = 1)

sphe<-createPao(data=sphe_count,unitcov=hab,survcov=obs)

is.pao(sphe)

names(sphe)
class(sphe)

sphe$unitcov
sphe$survcov

mod1_sphe<-occMod(model=list(psi~1,p~1),data=sphe,type="so")
mod2_sphe<-occMod(model=list(psi~Lat,p~1),data=sphe,type="so")
mod3_sphe<-occMod(model=list(psi~Long,p~1),data=sphe,type="so")
mod4_sphe<-occMod(model=list(psi~Lat+Long,p~1),data=sphe,type="so")
mod5_sphe<-occMod(model=list(psi~Hab,p~1),data=sphe,type="so")
mod6_sphe<-occMod(model=list(psi~Hab+Depth,p~1),data=sphe,type="so")
mod7_sphe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sphe,type="so")
mod8_sphe<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sphe,type="so")
mod9_sphe<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sphe,type="so")
mod10_sphe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sphe,type="so")
mod11_sphe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sphe,type="so")
mod12_sphe<-occMod(model=list(psi~1,p~Effort),data=sphe,type="so")
mod13_sphe<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sphe,type="so")
mod14_sphe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sphe,type="so")
mod15_sphe<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sphe,type="so")
mod16_sphe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sphe,type="so")
mod17_sphe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sphe,type="so")
mod18_sphe<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sphe,type="so")
mod19_sphe<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sphe,type="so")
mod20_sphe<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sphe,type="so")

sphe_models<-list(mod1_sphe,mod2_sphe,mod3_sphe,mod4_sphe,mod5_sphe,mod6_sphe,mod7_sphe,mod8_sphe,mod9_sphe,mod10_sphe,mod11_sphe,mod12_sphe,mod13_sphe,mod14_sphe,mod15_sphe,mod16_sphe,mod17_sphe,mod18_sphe,mod19_sphe,mod20_sphe)
sphe_results<-createAicTable(sphe_models)
summary(sphe_results)
capture.output(sphe_results,file="mhi_sphe.txt")

write.table((sphe_results[["table"]]),file = "mhi_sphe_AICTable.csv",sep = ",")

sphe.psi.ma<-modAvg(aic.tab=sphe_results,param="psi",index = 1:nrow(sphe_results$table),conf = 0.95,predict = F,global_mhi)
sphe.p.ma<-modAvg(aic.tab=sphe_results,param="p",index = 1:nrow(sphe_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sphe.psi.ma,file="mhi_sphe_psi.csv",sep=",")
write.table(sphe.p.ma,file="mhi_sphe_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SPLE")
getwd()

sple_count<-read.csv("SPLE_count.csv")

sple_count<-data.frame(sple_count,row.names = 1)

sple<-createPao(data=sple_count,unitcov=hab,survcov=obs)

is.pao(sple)

names(sple)
class(sple)

sple$unitcov
sple$survcov

mod1_sple<-occMod(model=list(psi~1,p~1),data=sple,type="so")
mod2_sple<-occMod(model=list(psi~Lat,p~1),data=sple,type="so")
mod3_sple<-occMod(model=list(psi~Long,p~1),data=sple,type="so")
mod4_sple<-occMod(model=list(psi~Lat+Long,p~1),data=sple,type="so")
mod5_sple<-occMod(model=list(psi~Hab,p~1),data=sple,type="so")
mod6_sple<-occMod(model=list(psi~Hab+Depth,p~1),data=sple,type="so")
mod7_sple<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sple,type="so")
mod8_sple<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sple,type="so")
mod9_sple<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sple,type="so")
mod10_sple<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sple,type="so")
mod11_sple<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sple,type="so")
mod12_sple<-occMod(model=list(psi~1,p~Effort),data=sple,type="so")
mod13_sple<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sple,type="so")
mod14_sple<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sple,type="so")
mod15_sple<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sple,type="so")
mod16_sple<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sple,type="so")
mod17_sple<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sple,type="so")
mod18_sple<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sple,type="so")
mod19_sple<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sple,type="so")
mod20_sple<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sple,type="so")

sple_models<-list(mod1_sple,mod2_sple,mod3_sple,mod4_sple,mod5_sple,mod6_sple,mod7_sple,mod8_sple,mod9_sple,mod10_sple,mod11_sple,mod12_sple,mod13_sple,mod14_sple,mod15_sple,mod16_sple,mod17_sple,mod18_sple,mod19_sple,mod20_sple)
sple_results<-createAicTable(sple_models)
summary(sple_results)
capture.output(sple_results,file="mhi_sple.txt")

write.table((sple_results[["table"]]),file = "mhi_sple_AICTable.csv",sep = ",")

sple.psi.ma<-modAvg(aic.tab=sple_results,param="psi",index = 1:nrow(sple_results$table),conf = 0.95,predict = F,global_mhi)
sple.p.ma<-modAvg(aic.tab=sple_results,param="p",index = 1:nrow(sple_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sple.psi.ma,file="mhi_sple_psi.csv",sep=",")
write.table(sple.p.ma,file="mhi_sple_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/STBA")
getwd()

stba_count<-read.csv("STBA_count.csv")

stba_count<-data.frame(stba_count,row.names = 1)

stba<-createPao(data=stba_count,unitcov=hab,survcov=obs)

is.pao(stba)

names(stba)
class(stba)

stba$unitcov
stba$survcov

mod1_stba<-occMod(model=list(psi~1,p~1),data=stba,type="so")
mod2_stba<-occMod(model=list(psi~Lat,p~1),data=stba,type="so")
mod3_stba<-occMod(model=list(psi~Long,p~1),data=stba,type="so")
mod4_stba<-occMod(model=list(psi~Lat+Long,p~1),data=stba,type="so")
mod5_stba<-occMod(model=list(psi~Hab,p~1),data=stba,type="so")
mod6_stba<-occMod(model=list(psi~Hab+Depth,p~1),data=stba,type="so")
mod7_stba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=stba,type="so")
mod8_stba<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=stba,type="so")
mod9_stba<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=stba,type="so")
mod10_stba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=stba,type="so")
mod11_stba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=stba,type="so")
mod12_stba<-occMod(model=list(psi~1,p~Effort),data=stba,type="so")
mod13_stba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=stba,type="so")
mod14_stba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=stba,type="so")
mod15_stba<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=stba,type="so")
mod16_stba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=stba,type="so")
mod17_stba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=stba,type="so")
mod18_stba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=stba,type="so")
mod19_stba<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=stba,type="so")
mod20_stba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=stba,type="so")

stba_models<-list(mod1_stba,mod2_stba,mod3_stba,mod4_stba,mod5_stba,mod6_stba,mod7_stba,mod8_stba,mod9_stba,mod10_stba,mod11_stba,mod12_stba,mod13_stba,mod14_stba,mod15_stba,mod16_stba,mod17_stba,mod18_stba,mod19_stba,mod20_stba)
stba_results<-createAicTable(stba_models)
summary(stba_results)
capture.output(stba_results,file="mhi_stba.txt")

write.table((stba_results[["table"]]),file = "mhi_stba_AICTable.csv",sep = ",")

stba.psi.ma<-modAvg(aic.tab=stba_results,param="psi",index = 1:nrow(stba_results$table),conf = 0.95,predict = F,global_mhi)
stba.p.ma<-modAvg(aic.tab=stba_results,param="p",index = 1:nrow(stba_results$table),conf = 0.95,predict = F,global_mhi)

write.table(stba.psi.ma,file="mhi_stba_psi.csv",sep=",")
write.table(stba.p.ma,file="mhi_stba_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/STFA")
getwd()

stfa_count<-read.csv("STFA_count.csv")

stfa_count<-data.frame(stfa_count,row.names = 1)

stfa<-createPao(data=stfa_count,unitcov=hab,survcov=obs)

is.pao(stfa)

names(stfa)
class(stfa)

stfa$unitcov
stfa$survcov

mod1_stfa<-occMod(model=list(psi~1,p~1),data=stfa,type="so")
mod2_stfa<-occMod(model=list(psi~Lat,p~1),data=stfa,type="so")
mod3_stfa<-occMod(model=list(psi~Long,p~1),data=stfa,type="so")
mod4_stfa<-occMod(model=list(psi~Lat+Long,p~1),data=stfa,type="so")
mod5_stfa<-occMod(model=list(psi~Hab,p~1),data=stfa,type="so")
mod6_stfa<-occMod(model=list(psi~Hab+Depth,p~1),data=stfa,type="so")
mod7_stfa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=stfa,type="so")
mod8_stfa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=stfa,type="so")
mod9_stfa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=stfa,type="so")
mod10_stfa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=stfa,type="so")
mod11_stfa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=stfa,type="so")
mod12_stfa<-occMod(model=list(psi~1,p~Effort),data=stfa,type="so")
mod13_stfa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=stfa,type="so")
mod14_stfa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=stfa,type="so")
mod15_stfa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=stfa,type="so")
mod16_stfa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=stfa,type="so")
mod17_stfa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=stfa,type="so")
mod18_stfa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=stfa,type="so")
mod19_stfa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=stfa,type="so")
mod20_stfa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=stfa,type="so")

stfa_models<-list(mod1_stfa,mod2_stfa,mod3_stfa,mod4_stfa,mod5_stfa,mod6_stfa,mod7_stfa,mod8_stfa,mod9_stfa,mod10_stfa,mod11_stfa,mod12_stfa,mod13_stfa,mod14_stfa,mod15_stfa,mod16_stfa,mod17_stfa,mod18_stfa,mod19_stfa,mod20_stfa)
stfa_results<-createAicTable(stfa_models)
summary(stfa_results)
capture.output(stfa_results,file="mhi_stfa.txt")

write.table((stfa_results[["table"]]),file = "mhi_stfa_AICTable.csv",sep = ",")

stfa.psi.ma<-modAvg(aic.tab=stfa_results,param="psi",index = 1:nrow(stfa_results$table),conf = 0.95,predict = F,global_mhi)
stfa.p.ma<-modAvg(aic.tab=stfa_results,param="p",index = 1:nrow(stfa_results$table),conf = 0.95,predict = F,global_mhi)

write.table(stfa.psi.ma,file="mhi_stfa_psi.csv",sep=",")
write.table(stfa.p.ma,file="mhi_stfa_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/STSP")
getwd()

stsp_count<-read.csv("STSP_count.csv")

stsp_count<-data.frame(stsp_count,row.names = 1)

stsp<-createPao(data=stsp_count,unitcov=hab,survcov=obs)

is.pao(stsp)

names(stsp)
class(stsp)

stsp$unitcov
stsp$survcov

mod1_stsp<-occMod(model=list(psi~1,p~1),data=stsp,type="so")
mod2_stsp<-occMod(model=list(psi~Lat,p~1),data=stsp,type="so")
mod3_stsp<-occMod(model=list(psi~Long,p~1),data=stsp,type="so")
mod4_stsp<-occMod(model=list(psi~Lat+Long,p~1),data=stsp,type="so")
mod5_stsp<-occMod(model=list(psi~Hab,p~1),data=stsp,type="so")
mod6_stsp<-occMod(model=list(psi~Hab+Depth,p~1),data=stsp,type="so")
mod7_stsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=stsp,type="so")
mod8_stsp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=stsp,type="so")
mod9_stsp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=stsp,type="so")
mod10_stsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=stsp,type="so")
mod11_stsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=stsp,type="so")
mod12_stsp<-occMod(model=list(psi~1,p~Effort),data=stsp,type="so")
mod13_stsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=stsp,type="so")
mod14_stsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=stsp,type="so")
mod15_stsp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=stsp,type="so")
mod16_stsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=stsp,type="so")
mod17_stsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=stsp,type="so")
mod18_stsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=stsp,type="so")
mod19_stsp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=stsp,type="so")
mod20_stsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=stsp,type="so")

stsp_models<-list(mod1_stsp,mod2_stsp,mod3_stsp,mod4_stsp,mod5_stsp,mod6_stsp,mod7_stsp,mod8_stsp,mod9_stsp,mod10_stsp,mod11_stsp,mod12_stsp,mod13_stsp,mod14_stsp,mod15_stsp,mod16_stsp,mod17_stsp,mod18_stsp,mod19_stsp,mod20_stsp)
stsp_results<-createAicTable(stsp_models)
summary(stsp_results)
capture.output(stsp_results,file="mhi_stsp.txt")

write.table((stsp_results[["table"]]),file = "mhi_stsp_AICTable.csv",sep = ",")

stsp.psi.ma<-modAvg(aic.tab=stsp_results,param="psi",index = 1:nrow(stsp_results$table),conf = 0.95,predict = F,global_mhi)
stsp.p.ma<-modAvg(aic.tab=stsp_results,param="p",index = 1:nrow(stsp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(stsp.psi.ma,file="mhi_stsp_psi.csv",sep=",")
write.table(stsp.p.ma,file="mhi_stsp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SUBU")
getwd()

subu_count<-read.csv("SUBU_count.csv")

subu_count<-data.frame(subu_count,row.names = 1)

subu<-createPao(data=subu_count,unitcov=hab,survcov=obs)

is.pao(subu)

names(subu)
class(subu)

subu$unitcov
subu$survcov

mod1_subu<-occMod(model=list(psi~1,p~1),data=subu,type="so")
mod2_subu<-occMod(model=list(psi~Lat,p~1),data=subu,type="so")
mod3_subu<-occMod(model=list(psi~Long,p~1),data=subu,type="so")
mod4_subu<-occMod(model=list(psi~Lat+Long,p~1),data=subu,type="so")
mod5_subu<-occMod(model=list(psi~Hab,p~1),data=subu,type="so")
mod6_subu<-occMod(model=list(psi~Hab+Depth,p~1),data=subu,type="so")
mod7_subu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=subu,type="so")
mod8_subu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=subu,type="so")
mod9_subu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=subu,type="so")
mod10_subu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=subu,type="so")
mod11_subu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=subu,type="so")
mod12_subu<-occMod(model=list(psi~1,p~Effort),data=subu,type="so")
mod13_subu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=subu,type="so")
mod14_subu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=subu,type="so")
mod15_subu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=subu,type="so")
mod16_subu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=subu,type="so")
mod17_subu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=subu,type="so")
mod18_subu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=subu,type="so")
mod19_subu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=subu,type="so")
mod20_subu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=subu,type="so")

subu_models<-list(mod1_subu,mod2_subu,mod3_subu,mod4_subu,mod5_subu,mod6_subu,mod7_subu,mod8_subu,mod9_subu,mod10_subu,mod11_subu,mod12_subu,mod13_subu,mod14_subu,mod15_subu,mod16_subu,mod17_subu,mod18_subu,mod19_subu,mod20_subu)
subu_results<-createAicTable(subu_models)
summary(subu_results)
capture.output(subu_results,file="mhi_subu.txt")

write.table((subu_results[["table"]]),file = "mhi_subu_AICTable.csv",sep = ",")

subu.psi.ma<-modAvg(aic.tab=subu_results,param="psi",index = 1:nrow(subu_results$table),conf = 0.95,predict = F,global_mhi)
subu.p.ma<-modAvg(aic.tab=subu_results,param="p",index = 1:nrow(subu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(subu.psi.ma,file="mhi_subu_psi.csv",sep=",")
write.table(subu.p.ma,file="mhi_subu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SUFR")
getwd()

sufr_count<-read.csv("SUFR_count.csv")

sufr_count<-data.frame(sufr_count,row.names = 1)

sufr<-createPao(data=sufr_count,unitcov=hab,survcov=obs)

is.pao(sufr)

names(sufr)
class(sufr)

sufr$unitcov
sufr$survcov

mod1_sufr<-occMod(model=list(psi~1,p~1),data=sufr,type="so")
mod2_sufr<-occMod(model=list(psi~Lat,p~1),data=sufr,type="so")
mod3_sufr<-occMod(model=list(psi~Long,p~1),data=sufr,type="so")
mod4_sufr<-occMod(model=list(psi~Lat+Long,p~1),data=sufr,type="so")
mod5_sufr<-occMod(model=list(psi~Hab,p~1),data=sufr,type="so")
mod6_sufr<-occMod(model=list(psi~Hab+Depth,p~1),data=sufr,type="so")
mod7_sufr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sufr,type="so")
mod8_sufr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sufr,type="so")
mod9_sufr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sufr,type="so")
mod10_sufr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sufr,type="so")
mod11_sufr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sufr,type="so")
mod12_sufr<-occMod(model=list(psi~1,p~Effort),data=sufr,type="so")
mod13_sufr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sufr,type="so")
mod14_sufr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sufr,type="so")
mod15_sufr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sufr,type="so")
mod16_sufr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sufr,type="so")
mod17_sufr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sufr,type="so")
mod18_sufr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sufr,type="so")
mod19_sufr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sufr,type="so")
mod20_sufr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sufr,type="so")

sufr_models<-list(mod1_sufr,mod2_sufr,mod3_sufr,mod4_sufr,mod5_sufr,mod6_sufr,mod7_sufr,mod8_sufr,mod9_sufr,mod10_sufr,mod11_sufr,mod12_sufr,mod13_sufr,mod14_sufr,mod15_sufr,mod16_sufr,mod17_sufr,mod18_sufr,mod19_sufr,mod20_sufr)
sufr_results<-createAicTable(sufr_models)
summary(sufr_results)
capture.output(sufr_results,file="mhi_sufr.txt")

write.table((sufr_results[["table"]]),file = "mhi_sufr_AICTable.csv",sep = ",")

sufr.psi.ma<-modAvg(aic.tab=sufr_results,param="psi",index = 1:nrow(sufr_results$table),conf = 0.95,predict = F,global_mhi)
sufr.p.ma<-modAvg(aic.tab=sufr_results,param="p",index = 1:nrow(sufr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sufr.psi.ma,file="mhi_sufr_psi.csv",sep=",")
write.table(sufr.p.ma,file="mhi_sufr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SURG")
getwd()

surg_count<-read.csv("SURG_count.csv")

surg_count<-data.frame(surg_count,row.names = 1)

surg<-createPao(data=surg_count,unitcov=hab,survcov=obs)

is.pao(surg)

names(surg)
class(surg)

surg$unitcov
surg$survcov

mod1_surg<-occMod(model=list(psi~1,p~1),data=surg,type="so")
mod2_surg<-occMod(model=list(psi~Lat,p~1),data=surg,type="so")
mod3_surg<-occMod(model=list(psi~Long,p~1),data=surg,type="so")
mod4_surg<-occMod(model=list(psi~Lat+Long,p~1),data=surg,type="so")
mod5_surg<-occMod(model=list(psi~Hab,p~1),data=surg,type="so")
mod6_surg<-occMod(model=list(psi~Hab+Depth,p~1),data=surg,type="so")
mod7_surg<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=surg,type="so")
mod8_surg<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=surg,type="so")
mod9_surg<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=surg,type="so")
mod10_surg<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=surg,type="so")
mod11_surg<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=surg,type="so")
mod12_surg<-occMod(model=list(psi~1,p~Effort),data=surg,type="so")
mod13_surg<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=surg,type="so")
mod14_surg<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=surg,type="so")
mod15_surg<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=surg,type="so")
mod16_surg<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=surg,type="so")
mod17_surg<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=surg,type="so")
mod18_surg<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=surg,type="so")
mod19_surg<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=surg,type="so")
mod20_surg<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=surg,type="so")

surg_models<-list(mod1_surg,mod2_surg,mod3_surg,mod4_surg,mod5_surg,mod6_surg,mod7_surg,mod8_surg,mod9_surg,mod10_surg,mod11_surg,mod12_surg,mod13_surg,mod14_surg,mod15_surg,mod16_surg,mod17_surg,mod18_surg,mod19_surg,mod20_surg)
surg_results<-createAicTable(surg_models)
summary(surg_results)
capture.output(surg_results,file="mhi_surg.txt")

write.table((surg_results[["table"]]),file = "mhi_surg_AICTable.csv",sep = ",")

surg.psi.ma<-modAvg(aic.tab=surg_results,param="psi",index = 1:nrow(surg_results$table),conf = 0.95,predict = F,global_mhi)
surg.p.ma<-modAvg(aic.tab=surg_results,param="p",index = 1:nrow(surg_results$table),conf = 0.95,predict = F,global_mhi)

write.table(surg.psi.ma,file="mhi_surg_psi.csv",sep=",")
write.table(surg.p.ma,file="mhi_surg_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SYBI")
getwd()

sybi_count<-read.csv("SYBI_count.csv")

sybi_count<-data.frame(sybi_count,row.names = 1)

sybi<-createPao(data=sybi_count,unitcov=hab,survcov=obs)

is.pao(sybi)

names(sybi)
class(sybi)

sybi$unitcov
sybi$survcov

mod1_sybi<-occMod(model=list(psi~1,p~1),data=sybi,type="so")
mod2_sybi<-occMod(model=list(psi~Lat,p~1),data=sybi,type="so")
mod3_sybi<-occMod(model=list(psi~Long,p~1),data=sybi,type="so")
mod4_sybi<-occMod(model=list(psi~Lat+Long,p~1),data=sybi,type="so")
mod5_sybi<-occMod(model=list(psi~Hab,p~1),data=sybi,type="so")
mod6_sybi<-occMod(model=list(psi~Hab+Depth,p~1),data=sybi,type="so")
mod7_sybi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=sybi,type="so")
mod8_sybi<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=sybi,type="so")
mod9_sybi<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=sybi,type="so")
mod10_sybi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sybi,type="so")
mod11_sybi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sybi,type="so")
mod12_sybi<-occMod(model=list(psi~1,p~Effort),data=sybi,type="so")
mod13_sybi<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sybi,type="so")
mod14_sybi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=sybi,type="so")
mod15_sybi<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=sybi,type="so")
mod16_sybi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=sybi,type="so")
mod17_sybi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=sybi,type="so")
mod18_sybi<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=sybi,type="so")
mod19_sybi<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=sybi,type="so")
mod20_sybi<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=sybi,type="so")

sybi_models<-list(mod1_sybi,mod2_sybi,mod3_sybi,mod4_sybi,mod5_sybi,mod6_sybi,mod7_sybi,mod8_sybi,mod9_sybi,mod10_sybi,mod11_sybi,mod12_sybi,mod13_sybi,mod14_sybi,mod15_sybi,mod16_sybi,mod17_sybi,mod18_sybi,mod19_sybi,mod20_sybi)
sybi_results<-createAicTable(sybi_models)
summary(sybi_results)
capture.output(sybi_results,file="mhi_sybi.txt")

write.table((sybi_results[["table"]]),file = "mhi_sybi_AICTable.csv",sep = ",")

sybi.psi.ma<-modAvg(aic.tab=sybi_results,param="psi",index = 1:nrow(sybi_results$table),conf = 0.95,predict = F,global_mhi)
sybi.p.ma<-modAvg(aic.tab=sybi_results,param="p",index = 1:nrow(sybi_results$table),conf = 0.95,predict = F,global_mhi)

write.table(sybi.psi.ma,file="mhi_sybi_psi.csv",sep=",")
write.table(sybi.p.ma,file="mhi_sybi_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SYUL")
getwd()

syul_count<-read.csv("SYUL_count.csv")

syul_count<-data.frame(syul_count,row.names = 1)

syul<-createPao(data=syul_count,unitcov=hab,survcov=obs)

is.pao(syul)

names(syul)
class(syul)

syul$unitcov
syul$survcov

mod1_syul<-occMod(model=list(psi~1,p~1),data=syul,type="so")
mod2_syul<-occMod(model=list(psi~Lat,p~1),data=syul,type="so")
mod3_syul<-occMod(model=list(psi~Long,p~1),data=syul,type="so")
mod4_syul<-occMod(model=list(psi~Lat+Long,p~1),data=syul,type="so")
mod5_syul<-occMod(model=list(psi~Hab,p~1),data=syul,type="so")
mod6_syul<-occMod(model=list(psi~Hab+Depth,p~1),data=syul,type="so")
mod7_syul<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=syul,type="so")
mod8_syul<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=syul,type="so")
mod9_syul<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=syul,type="so")
mod10_syul<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=syul,type="so")
mod11_syul<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=syul,type="so")
mod12_syul<-occMod(model=list(psi~1,p~Effort),data=syul,type="so")
mod13_syul<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=syul,type="so")
mod14_syul<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=syul,type="so")
mod15_syul<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=syul,type="so")
mod16_syul<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=syul,type="so")
mod17_syul<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=syul,type="so")
mod18_syul<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=syul,type="so")
mod19_syul<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=syul,type="so")
mod20_syul<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=syul,type="so")

syul_models<-list(mod1_syul,mod2_syul,mod3_syul,mod4_syul,mod5_syul,mod6_syul,mod7_syul,mod8_syul,mod9_syul,mod10_syul,mod11_syul,mod12_syul,mod13_syul,mod14_syul,mod15_syul,mod16_syul,mod17_syul,mod18_syul,mod19_syul,mod20_syul)
syul_results<-createAicTable(syul_models)
summary(syul_results)
capture.output(syul_results,file="mhi_syul.txt")

write.table((syul_results[["table"]]),file = "mhi_syul_AICTable.csv",sep = ",")

syul.psi.ma<-modAvg(aic.tab=syul_results,param="psi",index = 1:nrow(syul_results$table),conf = 0.95,predict = F,global_mhi)
syul.p.ma<-modAvg(aic.tab=syul_results,param="p",index = 1:nrow(syul_results$table),conf = 0.95,predict = F,global_mhi)

write.table(syul.psi.ma,file="mhi_syul_psi.csv",sep=",")
write.table(syul.p.ma,file="mhi_syul_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/SYVA")
getwd()

syva_count<-read.csv("SYVA_count.csv")

syva_count<-data.frame(syva_count,row.names = 1)

syva<-createPao(data=syva_count,unitcov=hab,survcov=obs)

is.pao(syva)

names(syva)
class(syva)

syva$unitcov
syva$survcov

mod1_syva<-occMod(model=list(psi~1,p~1),data=syva,type="so")
mod2_syva<-occMod(model=list(psi~Lat,p~1),data=syva,type="so")
mod3_syva<-occMod(model=list(psi~Long,p~1),data=syva,type="so")
mod4_syva<-occMod(model=list(psi~Lat+Long,p~1),data=syva,type="so")
mod5_syva<-occMod(model=list(psi~Hab,p~1),data=syva,type="so")
mod6_syva<-occMod(model=list(psi~Hab+Depth,p~1),data=syva,type="so")
mod7_syva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=syva,type="so")
mod8_syva<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=syva,type="so")
mod9_syva<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=syva,type="so")
mod10_syva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=syva,type="so")
mod11_syva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=syva,type="so")
mod12_syva<-occMod(model=list(psi~1,p~Effort),data=syva,type="so")
mod13_syva<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=syva,type="so")
mod14_syva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=syva,type="so")
mod15_syva<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=syva,type="so")
mod16_syva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=syva,type="so")
mod17_syva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=syva,type="so")
mod18_syva<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=syva,type="so")
mod19_syva<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=syva,type="so")
mod20_syva<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=syva,type="so")

syva_models<-list(mod1_syva,mod2_syva,mod3_syva,mod4_syva,mod5_syva,mod6_syva,mod7_syva,mod8_syva,mod9_syva,mod10_syva,mod11_syva,mod12_syva,mod13_syva,mod14_syva,mod15_syva,mod16_syva,mod17_syva,mod18_syva,mod19_syva,mod20_syva)
syva_results<-createAicTable(syva_models)
summary(syva_results)
capture.output(syva_results,file="mhi_syva.txt")

write.table((syva_results[["table"]]),file = "mhi_syva_AICTable.csv",sep = ",")

syva.psi.ma<-modAvg(aic.tab=syva_results,param="psi",index = 1:nrow(syva_results$table),conf = 0.95,predict = F,global_mhi)
syva.p.ma<-modAvg(aic.tab=syva_results,param="p",index = 1:nrow(syva_results$table),conf = 0.95,predict = F,global_mhi)

write.table(syva.psi.ma,file="mhi_syva_psi.csv",sep=",")
write.table(syva.p.ma,file="mhi_syva_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/TATR")
getwd()

tatr_count<-read.csv("TATR_count.csv")

tatr_count<-data.frame(tatr_count,row.names = 1)

tatr<-createPao(data=tatr_count,unitcov=hab,survcov=obs)

is.pao(tatr)

names(tatr)
class(tatr)

tatr$unitcov
tatr$survcov

mod1_tatr<-occMod(model=list(psi~1,p~1),data=tatr,type="so")
mod2_tatr<-occMod(model=list(psi~Lat,p~1),data=tatr,type="so")
mod3_tatr<-occMod(model=list(psi~Long,p~1),data=tatr,type="so")
mod4_tatr<-occMod(model=list(psi~Lat+Long,p~1),data=tatr,type="so")
mod5_tatr<-occMod(model=list(psi~Hab,p~1),data=tatr,type="so")
mod6_tatr<-occMod(model=list(psi~Hab+Depth,p~1),data=tatr,type="so")
mod7_tatr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=tatr,type="so")
mod8_tatr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=tatr,type="so")
mod9_tatr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=tatr,type="so")
mod10_tatr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=tatr,type="so")
mod11_tatr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=tatr,type="so")
mod12_tatr<-occMod(model=list(psi~1,p~Effort),data=tatr,type="so")
mod13_tatr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=tatr,type="so")
mod14_tatr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=tatr,type="so")
mod15_tatr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=tatr,type="so")
mod16_tatr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=tatr,type="so")
mod17_tatr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=tatr,type="so")
mod18_tatr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=tatr,type="so")
mod19_tatr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=tatr,type="so")
mod20_tatr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=tatr,type="so")

tatr_models<-list(mod1_tatr,mod2_tatr,mod3_tatr,mod4_tatr,mod5_tatr,mod6_tatr,mod7_tatr,mod8_tatr,mod9_tatr,mod10_tatr,mod11_tatr,mod12_tatr,mod13_tatr,mod14_tatr,mod15_tatr,mod16_tatr,mod17_tatr,mod18_tatr,mod19_tatr,mod20_tatr)
tatr_results<-createAicTable(tatr_models)
summary(tatr_results)
capture.output(tatr_results,file="mhi_tatr.txt")

write.table((tatr_results[["table"]]),file = "mhi_tatr_AICTable.csv",sep = ",")

tatr.psi.ma<-modAvg(aic.tab=tatr_results,param="psi",index = 1:nrow(tatr_results$table),conf = 0.95,predict = F,global_mhi)
tatr.p.ma<-modAvg(aic.tab=tatr_results,param="p",index = 1:nrow(tatr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(tatr.psi.ma,file="mhi_tatr_psi.csv",sep=",")
write.table(tatr.p.ma,file="mhi_tatr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/THBA")
getwd()

thba_count<-read.csv("THBA_count.csv")

thba_count<-data.frame(thba_count,row.names = 1)

thba<-createPao(data=thba_count,unitcov=hab,survcov=obs)

is.pao(thba)

names(thba)
class(thba)

thba$unitcov
thba$survcov

mod1_thba<-occMod(model=list(psi~1,p~1),data=thba,type="so")
mod2_thba<-occMod(model=list(psi~Lat,p~1),data=thba,type="so")
mod3_thba<-occMod(model=list(psi~Long,p~1),data=thba,type="so")
mod4_thba<-occMod(model=list(psi~Lat+Long,p~1),data=thba,type="so")
mod5_thba<-occMod(model=list(psi~Hab,p~1),data=thba,type="so")
mod6_thba<-occMod(model=list(psi~Hab+Depth,p~1),data=thba,type="so")
mod7_thba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=thba,type="so")
mod8_thba<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=thba,type="so")
mod9_thba<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=thba,type="so")
mod10_thba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thba,type="so")
mod11_thba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thba,type="so")
mod12_thba<-occMod(model=list(psi~1,p~Effort),data=thba,type="so")
mod13_thba<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thba,type="so")
mod14_thba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=thba,type="so")
mod15_thba<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=thba,type="so")
mod16_thba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thba,type="so")
mod17_thba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=thba,type="so")
mod18_thba<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thba,type="so")
mod19_thba<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thba,type="so")
mod20_thba<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=thba,type="so")

thba_models<-list(mod1_thba,mod2_thba,mod3_thba,mod4_thba,mod5_thba,mod6_thba,mod7_thba,mod8_thba,mod9_thba,mod10_thba,mod11_thba,mod12_thba,mod13_thba,mod14_thba,mod15_thba,mod16_thba,mod17_thba,mod18_thba,mod19_thba,mod20_thba)
thba_results<-createAicTable(thba_models)
summary(thba_results)
capture.output(thba_results,file="mhi_thba.txt")

write.table((thba_results[["table"]]),file = "mhi_thba_AICTable.csv",sep = ",")

thba.psi.ma<-modAvg(aic.tab=thba_results,param="psi",index = 1:nrow(thba_results$table),conf = 0.95,predict = F,global_mhi)
thba.p.ma<-modAvg(aic.tab=thba_results,param="p",index = 1:nrow(thba_results$table),conf = 0.95,predict = F,global_mhi)

write.table(thba.psi.ma,file="mhi_thba_psi.csv",sep=",")
write.table(thba.p.ma,file="mhi_thba_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/THDQ")
getwd()

thdq_count<-read.csv("THDQ_count.csv")

thdq_count<-data.frame(thdq_count,row.names = 1)

thdq<-createPao(data=thdq_count,unitcov=hab,survcov=obs)

is.pao(thdq)

names(thdq)
class(thdq)

thdq$unitcov
thdq$survcov

mod1_thdq<-occMod(model=list(psi~1,p~1),data=thdq,type="so")
mod2_thdq<-occMod(model=list(psi~Lat,p~1),data=thdq,type="so")
mod3_thdq<-occMod(model=list(psi~Long,p~1),data=thdq,type="so")
mod4_thdq<-occMod(model=list(psi~Lat+Long,p~1),data=thdq,type="so")
mod5_thdq<-occMod(model=list(psi~Hab,p~1),data=thdq,type="so")
mod6_thdq<-occMod(model=list(psi~Hab+Depth,p~1),data=thdq,type="so")
mod7_thdq<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=thdq,type="so")
mod8_thdq<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=thdq,type="so")
mod9_thdq<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=thdq,type="so")
mod10_thdq<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thdq,type="so")
mod11_thdq<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thdq,type="so")
mod12_thdq<-occMod(model=list(psi~1,p~Effort),data=thdq,type="so")
mod13_thdq<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thdq,type="so")
mod14_thdq<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=thdq,type="so")
mod15_thdq<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=thdq,type="so")
mod16_thdq<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thdq,type="so")
mod17_thdq<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=thdq,type="so")
mod18_thdq<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thdq,type="so")
mod19_thdq<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thdq,type="so")
mod20_thdq<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=thdq,type="so")

thdq_models<-list(mod1_thdq,mod2_thdq,mod3_thdq,mod4_thdq,mod5_thdq,mod6_thdq,mod7_thdq,mod8_thdq,mod9_thdq,mod10_thdq,mod11_thdq,mod12_thdq,mod13_thdq,mod14_thdq,mod15_thdq,mod16_thdq,mod17_thdq,mod18_thdq,mod19_thdq,mod20_thdq)
thdq_results<-createAicTable(thdq_models)
summary(thdq_results)
capture.output(thdq_results,file="mhi_thdq.txt")

write.table((thdq_results[["table"]]),file = "mhi_thdq_AICTable.csv",sep = ",")

thdq.psi.ma<-modAvg(aic.tab=thdq_results,param="psi",index = 1:nrow(thdq_results$table),conf = 0.95,predict = F,global_mhi)
thdq.p.ma<-modAvg(aic.tab=thdq_results,param="p",index = 1:nrow(thdq_results$table),conf = 0.95,predict = F,global_mhi)

write.table(thdq.psi.ma,file="mhi_thdq_psi.csv",sep=",")
write.table(thdq.p.ma,file="mhi_thdq_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/THDU")
getwd()

thdu_count<-read.csv("THDU_count.csv")

thdu_count<-data.frame(thdu_count,row.names = 1)

thdu<-createPao(data=thdu_count,unitcov=hab,survcov=obs)

is.pao(thdu)

names(thdu)
class(thdu)

thdu$unitcov
thdu$survcov

mod1_thdu<-occMod(model=list(psi~1,p~1),data=thdu,type="so")
mod2_thdu<-occMod(model=list(psi~Lat,p~1),data=thdu,type="so")
mod3_thdu<-occMod(model=list(psi~Long,p~1),data=thdu,type="so")
mod4_thdu<-occMod(model=list(psi~Lat+Long,p~1),data=thdu,type="so")
mod5_thdu<-occMod(model=list(psi~Hab,p~1),data=thdu,type="so")
mod6_thdu<-occMod(model=list(psi~Hab+Depth,p~1),data=thdu,type="so")
mod7_thdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=thdu,type="so")
mod8_thdu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=thdu,type="so")
mod9_thdu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=thdu,type="so")
mod10_thdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thdu,type="so")
mod11_thdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thdu,type="so")
mod12_thdu<-occMod(model=list(psi~1,p~Effort),data=thdu,type="so")
mod13_thdu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thdu,type="so")
mod14_thdu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=thdu,type="so")
mod15_thdu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=thdu,type="so")
mod16_thdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thdu,type="so")
mod17_thdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=thdu,type="so")
mod18_thdu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thdu,type="so")
mod19_thdu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thdu,type="so")
mod20_thdu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=thdu,type="so")

thdu_models<-list(mod1_thdu,mod2_thdu,mod3_thdu,mod4_thdu,mod5_thdu,mod6_thdu,mod7_thdu,mod8_thdu,mod9_thdu,mod10_thdu,mod11_thdu,mod12_thdu,mod13_thdu,mod14_thdu,mod15_thdu,mod16_thdu,mod17_thdu,mod18_thdu,mod19_thdu,mod20_thdu)
thdu_results<-createAicTable(thdu_models)
summary(thdu_results)
capture.output(thdu_results,file="mhi_thdu.txt")

write.table((thdu_results[["table"]]),file = "mhi_thdu_AICTable.csv",sep = ",")

thdu.psi.ma<-modAvg(aic.tab=thdu_results,param="psi",index = 1:nrow(thdu_results$table),conf = 0.95,predict = F,global_mhi)
thdu.p.ma<-modAvg(aic.tab=thdu_results,param="p",index = 1:nrow(thdu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(thdu.psi.ma,file="mhi_thdu_psi.csv",sep=",")
write.table(thdu.p.ma,file="mhi_thdu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/THLU")
getwd()

thlu_count<-read.csv("THLU_count.csv")

thlu_count<-data.frame(thlu_count,row.names = 1)

thlu<-createPao(data=thlu_count,unitcov=hab,survcov=obs)

is.pao(thlu)

names(thlu)
class(thlu)

thlu$unitcov
thlu$survcov

mod1_thlu<-occMod(model=list(psi~1,p~1),data=thlu,type="so")
mod2_thlu<-occMod(model=list(psi~Lat,p~1),data=thlu,type="so")
mod3_thlu<-occMod(model=list(psi~Long,p~1),data=thlu,type="so")
mod4_thlu<-occMod(model=list(psi~Lat+Long,p~1),data=thlu,type="so")
mod5_thlu<-occMod(model=list(psi~Hab,p~1),data=thlu,type="so")
mod6_thlu<-occMod(model=list(psi~Hab+Depth,p~1),data=thlu,type="so")
mod7_thlu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=thlu,type="so")
mod8_thlu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=thlu,type="so")
mod9_thlu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=thlu,type="so")
mod10_thlu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thlu,type="so")
mod11_thlu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thlu,type="so")
mod12_thlu<-occMod(model=list(psi~1,p~Effort),data=thlu,type="so")
mod13_thlu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thlu,type="so")
mod14_thlu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=thlu,type="so")
mod15_thlu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=thlu,type="so")
mod16_thlu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thlu,type="so")
mod17_thlu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=thlu,type="so")
mod18_thlu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thlu,type="so")
mod19_thlu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thlu,type="so")
mod20_thlu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=thlu,type="so")

thlu_models<-list(mod1_thlu,mod2_thlu,mod3_thlu,mod4_thlu,mod5_thlu,mod6_thlu,mod7_thlu,mod8_thlu,mod9_thlu,mod10_thlu,mod11_thlu,mod12_thlu,mod13_thlu,mod14_thlu,mod15_thlu,mod16_thlu,mod17_thlu,mod18_thlu,mod19_thlu,mod20_thlu)
thlu_results<-createAicTable(thlu_models)
summary(thlu_results)
capture.output(thlu_results,file="mhi_thlu.txt")

write.table((thlu_results[["table"]]),file = "mhi_thlu_AICTable.csv",sep = ",")

thlu.psi.ma<-modAvg(aic.tab=thlu_results,param="psi",index = 1:nrow(thlu_results$table),conf = 0.95,predict = F,global_mhi)
thlu.p.ma<-modAvg(aic.tab=thlu_results,param="p",index = 1:nrow(thlu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(thlu.psi.ma,file="mhi_thlu_psi.csv",sep=",")
write.table(thlu.p.ma,file="mhi_thlu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/THPU")
getwd()

thpu_count<-read.csv("THPU_count.csv")

thpu_count<-data.frame(thpu_count,row.names = 1)

thpu<-createPao(data=thpu_count,unitcov=hab,survcov=obs)

is.pao(thpu)

names(thpu)
class(thpu)

thpu$unitcov
thpu$survcov

mod1_thpu<-occMod(model=list(psi~1,p~1),data=thpu,type="so")
mod2_thpu<-occMod(model=list(psi~Lat,p~1),data=thpu,type="so")
mod3_thpu<-occMod(model=list(psi~Long,p~1),data=thpu,type="so")
mod4_thpu<-occMod(model=list(psi~Lat+Long,p~1),data=thpu,type="so")
mod5_thpu<-occMod(model=list(psi~Hab,p~1),data=thpu,type="so")
mod6_thpu<-occMod(model=list(psi~Hab+Depth,p~1),data=thpu,type="so")
mod7_thpu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=thpu,type="so")
mod8_thpu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=thpu,type="so")
mod9_thpu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=thpu,type="so")
mod10_thpu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thpu,type="so")
mod11_thpu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thpu,type="so")
mod12_thpu<-occMod(model=list(psi~1,p~Effort),data=thpu,type="so")
mod13_thpu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thpu,type="so")
mod14_thpu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=thpu,type="so")
mod15_thpu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=thpu,type="so")
mod16_thpu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thpu,type="so")
mod17_thpu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=thpu,type="so")
mod18_thpu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thpu,type="so")
mod19_thpu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thpu,type="so")
mod20_thpu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=thpu,type="so")

thpu_models<-list(mod1_thpu,mod2_thpu,mod3_thpu,mod4_thpu,mod5_thpu,mod6_thpu,mod7_thpu,mod8_thpu,mod9_thpu,mod10_thpu,mod11_thpu,mod12_thpu,mod13_thpu,mod14_thpu,mod15_thpu,mod16_thpu,mod17_thpu,mod18_thpu,mod19_thpu,mod20_thpu)
thpu_results<-createAicTable(thpu_models)
summary(thpu_results)
capture.output(thpu_results,file="mhi_thpu.txt")

write.table((thpu_results[["table"]]),file = "mhi_thpu_AICTable.csv",sep = ",")

thpu.psi.ma<-modAvg(aic.tab=thpu_results,param="psi",index = 1:nrow(thpu_results$table),conf = 0.95,predict = F,global_mhi)
thpu.p.ma<-modAvg(aic.tab=thpu_results,param="p",index = 1:nrow(thpu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(thpu.psi.ma,file="mhi_thpu_psi.csv",sep=",")
write.table(thpu.p.ma,file="mhi_thpu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/THQU")
getwd()

thqu_count<-read.csv("THQU_count.csv")

thqu_count<-data.frame(thqu_count,row.names = 1)

thqu<-createPao(data=thqu_count,unitcov=hab,survcov=obs)

is.pao(thqu)

names(thqu)
class(thqu)

thqu$unitcov
thqu$survcov

mod1_thqu<-occMod(model=list(psi~1,p~1),data=thqu,type="so")
mod2_thqu<-occMod(model=list(psi~Lat,p~1),data=thqu,type="so")
mod3_thqu<-occMod(model=list(psi~Long,p~1),data=thqu,type="so")
mod4_thqu<-occMod(model=list(psi~Lat+Long,p~1),data=thqu,type="so")
mod5_thqu<-occMod(model=list(psi~Hab,p~1),data=thqu,type="so")
mod6_thqu<-occMod(model=list(psi~Hab+Depth,p~1),data=thqu,type="so")
mod7_thqu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=thqu,type="so")
mod8_thqu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=thqu,type="so")
mod9_thqu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=thqu,type="so")
mod10_thqu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thqu,type="so")
mod11_thqu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thqu,type="so")
mod12_thqu<-occMod(model=list(psi~1,p~Effort),data=thqu,type="so")
mod13_thqu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thqu,type="so")
mod14_thqu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=thqu,type="so")
mod15_thqu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=thqu,type="so")
mod16_thqu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thqu,type="so")
mod17_thqu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=thqu,type="so")
mod18_thqu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thqu,type="so")
mod19_thqu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thqu,type="so")
mod20_thqu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=thqu,type="so")

thqu_models<-list(mod1_thqu,mod2_thqu,mod3_thqu,mod4_thqu,mod5_thqu,mod6_thqu,mod7_thqu,mod8_thqu,mod9_thqu,mod10_thqu,mod11_thqu,mod12_thqu,mod13_thqu,mod14_thqu,mod15_thqu,mod16_thqu,mod17_thqu,mod18_thqu,mod19_thqu,mod20_thqu)
thqu_results<-createAicTable(thqu_models)
summary(thqu_results)
capture.output(thqu_results,file="mhi_thqu.txt")

write.table((thqu_results[["table"]]),file = "mhi_thqu_AICTable.csv",sep = ",")

thqu.psi.ma<-modAvg(aic.tab=thqu_results,param="psi",index = 1:nrow(thqu_results$table),conf = 0.95,predict = F,global_mhi)
thqu.p.ma<-modAvg(aic.tab=thqu_results,param="p",index = 1:nrow(thqu_results$table),conf = 0.95,predict = F,global_mhi)

write.table(thqu.psi.ma,file="mhi_thqu_psi.csv",sep=",")
write.table(thqu.p.ma,file="mhi_thqu_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/THSP")
getwd()

thsp_count<-read.csv("THSP_count.csv")

thsp_count<-data.frame(thsp_count,row.names = 1)

thsp<-createPao(data=thsp_count,unitcov=hab,survcov=obs)

is.pao(thsp)

names(thsp)
class(thsp)

thsp$unitcov
thsp$survcov

mod1_thsp<-occMod(model=list(psi~1,p~1),data=thsp,type="so")
mod2_thsp<-occMod(model=list(psi~Lat,p~1),data=thsp,type="so")
mod3_thsp<-occMod(model=list(psi~Long,p~1),data=thsp,type="so")
mod4_thsp<-occMod(model=list(psi~Lat+Long,p~1),data=thsp,type="so")
mod5_thsp<-occMod(model=list(psi~Hab,p~1),data=thsp,type="so")
mod6_thsp<-occMod(model=list(psi~Hab+Depth,p~1),data=thsp,type="so")
mod7_thsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=thsp,type="so")
mod8_thsp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=thsp,type="so")
mod9_thsp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=thsp,type="so")
mod10_thsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thsp,type="so")
mod11_thsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thsp,type="so")
mod12_thsp<-occMod(model=list(psi~1,p~Effort),data=thsp,type="so")
mod13_thsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thsp,type="so")
mod14_thsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=thsp,type="so")
mod15_thsp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=thsp,type="so")
mod16_thsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thsp,type="so")
mod17_thsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=thsp,type="so")
mod18_thsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thsp,type="so")
mod19_thsp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thsp,type="so")
mod20_thsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=thsp,type="so")

thsp_models<-list(mod1_thsp,mod2_thsp,mod3_thsp,mod4_thsp,mod5_thsp,mod6_thsp,mod7_thsp,mod8_thsp,mod9_thsp,mod10_thsp,mod11_thsp,mod12_thsp,mod13_thsp,mod14_thsp,mod15_thsp,mod16_thsp,mod17_thsp,mod18_thsp,mod19_thsp,mod20_thsp)
thsp_results<-createAicTable(thsp_models)
summary(thsp_results)
capture.output(thsp_results,file="mhi_thsp.txt")

write.table((thsp_results[["table"]]),file = "mhi_thsp_AICTable.csv",sep = ",")

thsp.psi.ma<-modAvg(aic.tab=thsp_results,param="psi",index = 1:nrow(thsp_results$table),conf = 0.95,predict = F,global_mhi)
thsp.p.ma<-modAvg(aic.tab=thsp_results,param="p",index = 1:nrow(thsp_results$table),conf = 0.95,predict = F,global_mhi)

write.table(thsp.psi.ma,file="mhi_thsp_psi.csv",sep=",")
write.table(thsp.p.ma,file="mhi_thsp_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/THTR")
getwd()

thtr_count<-read.csv("THTR_count.csv")

thtr_count<-data.frame(thtr_count,row.names = 1)

thtr<-createPao(data=thtr_count,unitcov=hab,survcov=obs)

is.pao(thtr)

names(thtr)
class(thtr)

thtr$unitcov
thtr$survcov

mod1_thtr<-occMod(model=list(psi~1,p~1),data=thtr,type="so")
mod2_thtr<-occMod(model=list(psi~Lat,p~1),data=thtr,type="so")
mod3_thtr<-occMod(model=list(psi~Long,p~1),data=thtr,type="so")
mod4_thtr<-occMod(model=list(psi~Lat+Long,p~1),data=thtr,type="so")
mod5_thtr<-occMod(model=list(psi~Hab,p~1),data=thtr,type="so")
mod6_thtr<-occMod(model=list(psi~Hab+Depth,p~1),data=thtr,type="so")
mod7_thtr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=thtr,type="so")
mod8_thtr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=thtr,type="so")
mod9_thtr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=thtr,type="so")
mod10_thtr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thtr,type="so")
mod11_thtr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thtr,type="so")
mod12_thtr<-occMod(model=list(psi~1,p~Effort),data=thtr,type="so")
mod13_thtr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thtr,type="so")
mod14_thtr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=thtr,type="so")
mod15_thtr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=thtr,type="so")
mod16_thtr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=thtr,type="so")
mod17_thtr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=thtr,type="so")
mod18_thtr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=thtr,type="so")
mod19_thtr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=thtr,type="so")
mod20_thtr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=thtr,type="so")

thtr_models<-list(mod1_thtr,mod2_thtr,mod3_thtr,mod4_thtr,mod5_thtr,mod6_thtr,mod7_thtr,mod8_thtr,mod9_thtr,mod10_thtr,mod11_thtr,mod12_thtr,mod13_thtr,mod14_thtr,mod15_thtr,mod16_thtr,mod17_thtr,mod18_thtr,mod19_thtr,mod20_thtr)
thtr_results<-createAicTable(thtr_models)
summary(thtr_results)
capture.output(thtr_results,file="mhi_thtr.txt")

write.table((thtr_results[["table"]]),file = "mhi_thtr_AICTable.csv",sep = ",")

thtr.psi.ma<-modAvg(aic.tab=thtr_results,param="psi",index = 1:nrow(thtr_results$table),conf = 0.95,predict = F,global_mhi)
thtr.p.ma<-modAvg(aic.tab=thtr_results,param="p",index = 1:nrow(thtr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(thtr.psi.ma,file="mhi_thtr_psi.csv",sep=",")
write.table(thtr.p.ma,file="mhi_thtr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/TRIG")
getwd()

trig_count<-read.csv("TRIG_count.csv")

trig_count<-data.frame(trig_count,row.names = 1)

trig<-createPao(data=trig_count,unitcov=hab,survcov=obs)

is.pao(trig)

names(trig)
class(trig)

trig$unitcov
trig$survcov

mod1_trig<-occMod(model=list(psi~1,p~1),data=trig,type="so")
mod2_trig<-occMod(model=list(psi~Lat,p~1),data=trig,type="so")
mod3_trig<-occMod(model=list(psi~Long,p~1),data=trig,type="so")
mod4_trig<-occMod(model=list(psi~Lat+Long,p~1),data=trig,type="so")
mod5_trig<-occMod(model=list(psi~Hab,p~1),data=trig,type="so")
mod6_trig<-occMod(model=list(psi~Hab+Depth,p~1),data=trig,type="so")
mod7_trig<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=trig,type="so")
mod8_trig<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=trig,type="so")
mod9_trig<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=trig,type="so")
mod10_trig<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=trig,type="so")
mod11_trig<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=trig,type="so")
mod12_trig<-occMod(model=list(psi~1,p~Effort),data=trig,type="so")
mod13_trig<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=trig,type="so")
mod14_trig<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=trig,type="so")
mod15_trig<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=trig,type="so")
mod16_trig<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=trig,type="so")
mod17_trig<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=trig,type="so")
mod18_trig<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=trig,type="so")
mod19_trig<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=trig,type="so")
mod20_trig<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=trig,type="so")

trig_models<-list(mod1_trig,mod2_trig,mod3_trig,mod4_trig,mod5_trig,mod6_trig,mod7_trig,mod8_trig,mod9_trig,mod10_trig,mod11_trig,mod12_trig,mod13_trig,mod14_trig,mod15_trig,mod16_trig,mod17_trig,mod18_trig,mod19_trig,mod20_trig)
trig_results<-createAicTable(trig_models)
summary(trig_results)
capture.output(trig_results,file="mhi_trig.txt")

write.table((trig_results[["table"]]),file = "mhi_trig_AICTable.csv",sep = ",")

trig.psi.ma<-modAvg(aic.tab=trig_results,param="psi",index = 1:nrow(trig_results$table),conf = 0.95,predict = F,global_mhi)
trig.p.ma<-modAvg(aic.tab=trig_results,param="p",index = 1:nrow(trig_results$table),conf = 0.95,predict = F,global_mhi)

write.table(trig.psi.ma,file="mhi_trig_psi.csv",sep=",")
write.table(trig.p.ma,file="mhi_trig_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/TROB")
getwd()

trob_count<-read.csv("TROB_count.csv")

trob_count<-data.frame(trob_count,row.names = 1)

trob<-createPao(data=trob_count,unitcov=hab,survcov=obs)

is.pao(trob)

names(trob)
class(trob)

trob$unitcov
trob$survcov

mod1_trob<-occMod(model=list(psi~1,p~1),data=trob,type="so")
mod2_trob<-occMod(model=list(psi~Lat,p~1),data=trob,type="so")
mod3_trob<-occMod(model=list(psi~Long,p~1),data=trob,type="so")
mod4_trob<-occMod(model=list(psi~Lat+Long,p~1),data=trob,type="so")
mod5_trob<-occMod(model=list(psi~Hab,p~1),data=trob,type="so")
mod6_trob<-occMod(model=list(psi~Hab+Depth,p~1),data=trob,type="so")
mod7_trob<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=trob,type="so")
mod8_trob<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=trob,type="so")
mod9_trob<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=trob,type="so")
mod10_trob<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=trob,type="so")
mod11_trob<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=trob,type="so")
mod12_trob<-occMod(model=list(psi~1,p~Effort),data=trob,type="so")
mod13_trob<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=trob,type="so")
mod14_trob<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=trob,type="so")
mod15_trob<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=trob,type="so")
mod16_trob<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=trob,type="so")
mod17_trob<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=trob,type="so")
mod18_trob<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=trob,type="so")
mod19_trob<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=trob,type="so")
mod20_trob<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=trob,type="so")

trob_models<-list(mod1_trob,mod2_trob,mod3_trob,mod4_trob,mod5_trob,mod6_trob,mod7_trob,mod8_trob,mod9_trob,mod10_trob,mod11_trob,mod12_trob,mod13_trob,mod14_trob,mod15_trob,mod16_trob,mod17_trob,mod18_trob,mod19_trob,mod20_trob)
trob_results<-createAicTable(trob_models)
summary(trob_results)
capture.output(trob_results,file="mhi_trob.txt")

write.table((trob_results[["table"]]),file = "mhi_trob_AICTable.csv",sep = ",")

trob.psi.ma<-modAvg(aic.tab=trob_results,param="psi",index = 1:nrow(trob_results$table),conf = 0.95,predict = F,global_mhi)
trob.p.ma<-modAvg(aic.tab=trob_results,param="p",index = 1:nrow(trob_results$table),conf = 0.95,predict = F,global_mhi)

write.table(trob.psi.ma,file="mhi_trob_psi.csv",sep=",")
write.table(trob.p.ma,file="mhi_trob_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/TUNA")
getwd()

tuna_count<-read.csv("TUNA_count.csv")

tuna_count<-data.frame(tuna_count,row.names = 1)

tuna<-createPao(data=tuna_count,unitcov=hab,survcov=obs)

is.pao(tuna)

names(tuna)
class(tuna)

tuna$unitcov
tuna$survcov

mod1_tuna<-occMod(model=list(psi~1,p~1),data=tuna,type="so")
mod2_tuna<-occMod(model=list(psi~Lat,p~1),data=tuna,type="so")
mod3_tuna<-occMod(model=list(psi~Long,p~1),data=tuna,type="so")
mod4_tuna<-occMod(model=list(psi~Lat+Long,p~1),data=tuna,type="so")
mod5_tuna<-occMod(model=list(psi~Hab,p~1),data=tuna,type="so")
mod6_tuna<-occMod(model=list(psi~Hab+Depth,p~1),data=tuna,type="so")
mod7_tuna<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=tuna,type="so")
mod8_tuna<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=tuna,type="so")
mod9_tuna<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=tuna,type="so")
mod10_tuna<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=tuna,type="so")
mod11_tuna<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=tuna,type="so")
mod12_tuna<-occMod(model=list(psi~1,p~Effort),data=tuna,type="so")
mod13_tuna<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=tuna,type="so")
mod14_tuna<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=tuna,type="so")
mod15_tuna<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=tuna,type="so")
mod16_tuna<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=tuna,type="so")
mod17_tuna<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=tuna,type="so")
mod18_tuna<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=tuna,type="so")
mod19_tuna<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=tuna,type="so")
mod20_tuna<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=tuna,type="so")

tuna_models<-list(mod1_tuna,mod2_tuna,mod3_tuna,mod4_tuna,mod5_tuna,mod6_tuna,mod7_tuna,mod8_tuna,mod9_tuna,mod10_tuna,mod11_tuna,mod12_tuna,mod13_tuna,mod14_tuna,mod15_tuna,mod16_tuna,mod17_tuna,mod18_tuna,mod19_tuna,mod20_tuna)
tuna_results<-createAicTable(tuna_models)
summary(tuna_results)
capture.output(tuna_results,file="mhi_tuna.txt")

write.table((tuna_results[["table"]]),file = "mhi_tuna_AICTable.csv",sep = ",")

tuna.psi.ma<-modAvg(aic.tab=tuna_results,param="psi",index = 1:nrow(tuna_results$table),conf = 0.95,predict = F,global_mhi)
tuna.p.ma<-modAvg(aic.tab=tuna_results,param="p",index = 1:nrow(tuna_results$table),conf = 0.95,predict = F,global_mhi)

write.table(tuna.psi.ma,file="mhi_tuna_psi.csv",sep=",")
write.table(tuna.p.ma,file="mhi_tuna_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/TYCR")
getwd()

tycr_count<-read.csv("TYCR_count.csv")

tycr_count<-data.frame(tycr_count,row.names = 1)

tycr<-createPao(data=tycr_count,unitcov=hab,survcov=obs)

is.pao(tycr)

names(tycr)
class(tycr)

tycr$unitcov
tycr$survcov

mod1_tycr<-occMod(model=list(psi~1,p~1),data=tycr,type="so")
mod2_tycr<-occMod(model=list(psi~Lat,p~1),data=tycr,type="so")
mod3_tycr<-occMod(model=list(psi~Long,p~1),data=tycr,type="so")
mod4_tycr<-occMod(model=list(psi~Lat+Long,p~1),data=tycr,type="so")
mod5_tycr<-occMod(model=list(psi~Hab,p~1),data=tycr,type="so")
mod6_tycr<-occMod(model=list(psi~Hab+Depth,p~1),data=tycr,type="so")
mod7_tycr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=tycr,type="so")
mod8_tycr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=tycr,type="so")
mod9_tycr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=tycr,type="so")
mod10_tycr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=tycr,type="so")
mod11_tycr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=tycr,type="so")
mod12_tycr<-occMod(model=list(psi~1,p~Effort),data=tycr,type="so")
mod13_tycr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=tycr,type="so")
mod14_tycr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=tycr,type="so")
mod15_tycr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=tycr,type="so")
mod16_tycr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=tycr,type="so")
mod17_tycr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=tycr,type="so")
mod18_tycr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=tycr,type="so")
mod19_tycr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=tycr,type="so")
mod20_tycr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=tycr,type="so")

tycr_models<-list(mod1_tycr,mod2_tycr,mod3_tycr,mod4_tycr,mod5_tycr,mod6_tycr,mod7_tycr,mod8_tycr,mod9_tycr,mod10_tycr,mod11_tycr,mod12_tycr,mod13_tycr,mod14_tycr,mod15_tycr,mod16_tycr,mod17_tycr,mod18_tycr,mod19_tycr,mod20_tycr)
tycr_results<-createAicTable(tycr_models)
summary(tycr_results)
capture.output(tycr_results,file="mhi_tycr.txt")

write.table((tycr_results[["table"]]),file = "mhi_tycr_AICTable.csv",sep = ",")

tycr.psi.ma<-modAvg(aic.tab=tycr_results,param="psi",index = 1:nrow(tycr_results$table),conf = 0.95,predict = F,global_mhi)
tycr.p.ma<-modAvg(aic.tab=tycr_results,param="p",index = 1:nrow(tycr_results$table),conf = 0.95,predict = F,global_mhi)

write.table(tycr.psi.ma,file="mhi_tycr_psi.csv",sep=",")
write.table(tycr.p.ma,file="mhi_tycr_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/WRAS")
getwd()

wras_count<-read.csv("WRAS_count.csv")

wras_count<-data.frame(wras_count,row.names = 1)

wras<-createPao(data=wras_count,unitcov=hab,survcov=obs)

is.pao(wras)

names(wras)
class(wras)

wras$unitcov
wras$survcov

mod1_wras<-occMod(model=list(psi~1,p~1),data=wras,type="so")
mod2_wras<-occMod(model=list(psi~Lat,p~1),data=wras,type="so")
mod3_wras<-occMod(model=list(psi~Long,p~1),data=wras,type="so")
mod4_wras<-occMod(model=list(psi~Lat+Long,p~1),data=wras,type="so")
mod5_wras<-occMod(model=list(psi~Hab,p~1),data=wras,type="so")
mod6_wras<-occMod(model=list(psi~Hab+Depth,p~1),data=wras,type="so")
mod7_wras<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=wras,type="so")
mod8_wras<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=wras,type="so")
mod9_wras<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=wras,type="so")
mod10_wras<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=wras,type="so")
mod11_wras<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=wras,type="so")
mod12_wras<-occMod(model=list(psi~1,p~Effort),data=wras,type="so")
mod13_wras<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=wras,type="so")
mod14_wras<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=wras,type="so")
mod15_wras<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=wras,type="so")
mod16_wras<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=wras,type="so")
mod17_wras<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=wras,type="so")
mod18_wras<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=wras,type="so")
mod19_wras<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=wras,type="so")
mod20_wras<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=wras,type="so")

wras_models<-list(mod1_wras,mod2_wras,mod3_wras,mod4_wras,mod5_wras,mod6_wras,mod7_wras,mod8_wras,mod9_wras,mod10_wras,mod11_wras,mod12_wras,mod13_wras,mod14_wras,mod15_wras,mod16_wras,mod17_wras,mod18_wras,mod19_wras,mod20_wras)
wras_results<-createAicTable(wras_models)
summary(wras_results)
capture.output(wras_results,file="mhi_wras.txt")

write.table((wras_results[["table"]]),file = "mhi_wras_AICTable.csv",sep = ",")

wras.psi.ma<-modAvg(aic.tab=wras_results,param="psi",index = 1:nrow(wras_results$table),conf = 0.95,predict = F,global_mhi)
wras.p.ma<-modAvg(aic.tab=wras_results,param="p",index = 1:nrow(wras_results$table),conf = 0.95,predict = F,global_mhi)

write.table(wras.psi.ma,file="mhi_wras_psi.csv",sep=",")
write.table(wras.p.ma,file="mhi_wras_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/XAAU")
getwd()

xaau_count<-read.csv("XAAU_count.csv")

xaau_count<-data.frame(xaau_count,row.names = 1)

xaau<-createPao(data=xaau_count,unitcov=hab,survcov=obs)

is.pao(xaau)

names(xaau)
class(xaau)

xaau$unitcov
xaau$survcov

mod1_xaau<-occMod(model=list(psi~1,p~1),data=xaau,type="so")
mod2_xaau<-occMod(model=list(psi~Lat,p~1),data=xaau,type="so")
mod3_xaau<-occMod(model=list(psi~Long,p~1),data=xaau,type="so")
mod4_xaau<-occMod(model=list(psi~Lat+Long,p~1),data=xaau,type="so")
mod5_xaau<-occMod(model=list(psi~Hab,p~1),data=xaau,type="so")
mod6_xaau<-occMod(model=list(psi~Hab+Depth,p~1),data=xaau,type="so")
mod7_xaau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=xaau,type="so")
mod8_xaau<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=xaau,type="so")
mod9_xaau<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=xaau,type="so")
mod10_xaau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=xaau,type="so")
mod11_xaau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=xaau,type="so")
mod12_xaau<-occMod(model=list(psi~1,p~Effort),data=xaau,type="so")
mod13_xaau<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=xaau,type="so")
mod14_xaau<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=xaau,type="so")
mod15_xaau<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=xaau,type="so")
mod16_xaau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=xaau,type="so")
mod17_xaau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=xaau,type="so")
mod18_xaau<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=xaau,type="so")
mod19_xaau<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=xaau,type="so")
mod20_xaau<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=xaau,type="so")

xaau_models<-list(mod1_xaau,mod2_xaau,mod3_xaau,mod4_xaau,mod5_xaau,mod6_xaau,mod7_xaau,mod8_xaau,mod9_xaau,mod10_xaau,mod11_xaau,mod12_xaau,mod13_xaau,mod14_xaau,mod15_xaau,mod16_xaau,mod17_xaau,mod18_xaau,mod19_xaau,mod20_xaau)
xaau_results<-createAicTable(xaau_models)
summary(xaau_results)
capture.output(xaau_results,file="mhi_xaau.txt")

write.table((xaau_results[["table"]]),file = "mhi_xaau_AICTable.csv",sep = ",")

xaau.psi.ma<-modAvg(aic.tab=xaau_results,param="psi",index = 1:nrow(xaau_results$table),conf = 0.95,predict = F,global_mhi)
xaau.p.ma<-modAvg(aic.tab=xaau_results,param="p",index = 1:nrow(xaau_results$table),conf = 0.95,predict = F,global_mhi)

write.table(xaau.psi.ma,file="mhi_xaau_psi.csv",sep=",")
write.table(xaau.p.ma,file="mhi_xaau_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/XACA")
getwd()

xaca_count<-read.csv("XACA_count.csv")

xaca_count<-data.frame(xaca_count,row.names = 1)

xaca<-createPao(data=xaca_count,unitcov=hab,survcov=obs)

is.pao(xaca)

names(xaca)
class(xaca)

xaca$unitcov
xaca$survcov

mod1_xaca<-occMod(model=list(psi~1,p~1),data=xaca,type="so")
mod2_xaca<-occMod(model=list(psi~Lat,p~1),data=xaca,type="so")
mod3_xaca<-occMod(model=list(psi~Long,p~1),data=xaca,type="so")
mod4_xaca<-occMod(model=list(psi~Lat+Long,p~1),data=xaca,type="so")
mod5_xaca<-occMod(model=list(psi~Hab,p~1),data=xaca,type="so")
mod6_xaca<-occMod(model=list(psi~Hab+Depth,p~1),data=xaca,type="so")
mod7_xaca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=xaca,type="so")
mod8_xaca<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=xaca,type="so")
mod9_xaca<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=xaca,type="so")
mod10_xaca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=xaca,type="so")
mod11_xaca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=xaca,type="so")
mod12_xaca<-occMod(model=list(psi~1,p~Effort),data=xaca,type="so")
mod13_xaca<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=xaca,type="so")
mod14_xaca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=xaca,type="so")
mod15_xaca<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=xaca,type="so")
mod16_xaca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=xaca,type="so")
mod17_xaca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=xaca,type="so")
mod18_xaca<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=xaca,type="so")
mod19_xaca<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=xaca,type="so")
mod20_xaca<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=xaca,type="so")

xaca_models<-list(mod1_xaca,mod2_xaca,mod3_xaca,mod4_xaca,mod5_xaca,mod6_xaca,mod7_xaca,mod8_xaca,mod9_xaca,mod10_xaca,mod11_xaca,mod12_xaca,mod13_xaca,mod14_xaca,mod15_xaca,mod16_xaca,mod17_xaca,mod18_xaca,mod19_xaca,mod20_xaca)
xaca_results<-createAicTable(xaca_models)
summary(xaca_results)
capture.output(xaca_results,file="mhi_xaca.txt")

write.table((xaca_results[["table"]]),file = "mhi_xaca_AICTable.csv",sep = ",")

xaca.psi.ma<-modAvg(aic.tab=xaca_results,param="psi",index = 1:nrow(xaca_results$table),conf = 0.95,predict = F,global_mhi)
xaca.p.ma<-modAvg(aic.tab=xaca_results,param="p",index = 1:nrow(xaca_results$table),conf = 0.95,predict = F,global_mhi)

write.table(xaca.psi.ma,file="mhi_xaca_psi.csv",sep=",")
write.table(xaca.p.ma,file="mhi_xaca_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ZACO")
getwd()

zaco_count<-read.csv("ZACO_count.csv")

zaco_count<-data.frame(zaco_count,row.names = 1)

zaco<-createPao(data=zaco_count,unitcov=hab,survcov=obs)

is.pao(zaco)

names(zaco)
class(zaco)

zaco$unitcov
zaco$survcov

mod1_zaco<-occMod(model=list(psi~1,p~1),data=zaco,type="so")
mod2_zaco<-occMod(model=list(psi~Lat,p~1),data=zaco,type="so")
mod3_zaco<-occMod(model=list(psi~Long,p~1),data=zaco,type="so")
mod4_zaco<-occMod(model=list(psi~Lat+Long,p~1),data=zaco,type="so")
mod5_zaco<-occMod(model=list(psi~Hab,p~1),data=zaco,type="so")
mod6_zaco<-occMod(model=list(psi~Hab+Depth,p~1),data=zaco,type="so")
mod7_zaco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=zaco,type="so")
mod8_zaco<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=zaco,type="so")
mod9_zaco<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=zaco,type="so")
mod10_zaco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=zaco,type="so")
mod11_zaco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=zaco,type="so")
mod12_zaco<-occMod(model=list(psi~1,p~Effort),data=zaco,type="so")
mod13_zaco<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=zaco,type="so")
mod14_zaco<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=zaco,type="so")
mod15_zaco<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=zaco,type="so")
mod16_zaco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=zaco,type="so")
mod17_zaco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=zaco,type="so")
mod18_zaco<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=zaco,type="so")
mod19_zaco<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=zaco,type="so")
mod20_zaco<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=zaco,type="so")

zaco_models<-list(mod1_zaco,mod2_zaco,mod3_zaco,mod4_zaco,mod5_zaco,mod6_zaco,mod7_zaco,mod8_zaco,mod9_zaco,mod10_zaco,mod11_zaco,mod12_zaco,mod13_zaco,mod14_zaco,mod15_zaco,mod16_zaco,mod17_zaco,mod18_zaco,mod19_zaco,mod20_zaco)
zaco_results<-createAicTable(zaco_models)
summary(zaco_results)
capture.output(zaco_results,file="mhi_zaco.txt")

write.table((zaco_results[["table"]]),file = "mhi_zaco_AICTable.csv",sep = ",")

zaco.psi.ma<-modAvg(aic.tab=zaco_results,param="psi",index = 1:nrow(zaco_results$table),conf = 0.95,predict = F,global_mhi)
zaco.p.ma<-modAvg(aic.tab=zaco_results,param="p",index = 1:nrow(zaco_results$table),conf = 0.95,predict = F,global_mhi)

write.table(zaco.psi.ma,file="mhi_zaco_psi.csv",sep=",")
write.table(zaco.p.ma,file="mhi_zaco_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ZEFL")
getwd()

zefl_count<-read.csv("ZEFL_count.csv")

zefl_count<-data.frame(zefl_count,row.names = 1)

zefl<-createPao(data=zefl_count,unitcov=hab,survcov=obs)

is.pao(zefl)

names(zefl)
class(zefl)

zefl$unitcov
zefl$survcov

mod1_zefl<-occMod(model=list(psi~1,p~1),data=zefl,type="so")
mod2_zefl<-occMod(model=list(psi~Lat,p~1),data=zefl,type="so")
mod3_zefl<-occMod(model=list(psi~Long,p~1),data=zefl,type="so")
mod4_zefl<-occMod(model=list(psi~Lat+Long,p~1),data=zefl,type="so")
mod5_zefl<-occMod(model=list(psi~Hab,p~1),data=zefl,type="so")
mod6_zefl<-occMod(model=list(psi~Hab+Depth,p~1),data=zefl,type="so")
mod7_zefl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=zefl,type="so")
mod8_zefl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=zefl,type="so")
mod9_zefl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=zefl,type="so")
mod10_zefl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=zefl,type="so")
mod11_zefl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=zefl,type="so")
mod12_zefl<-occMod(model=list(psi~1,p~Effort),data=zefl,type="so")
mod13_zefl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=zefl,type="so")
mod14_zefl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=zefl,type="so")
mod15_zefl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=zefl,type="so")
mod16_zefl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=zefl,type="so")
mod17_zefl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=zefl,type="so")
mod18_zefl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=zefl,type="so")
mod19_zefl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=zefl,type="so")
mod20_zefl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=zefl,type="so")

zefl_models<-list(mod1_zefl,mod2_zefl,mod3_zefl,mod4_zefl,mod5_zefl,mod6_zefl,mod7_zefl,mod8_zefl,mod9_zefl,mod10_zefl,mod11_zefl,mod12_zefl,mod13_zefl,mod14_zefl,mod15_zefl,mod16_zefl,mod17_zefl,mod18_zefl,mod19_zefl,mod20_zefl)
zefl_results<-createAicTable(zefl_models)
summary(zefl_results)
capture.output(zefl_results,file="mhi_zefl.txt")

write.table((zefl_results[["table"]]),file = "mhi_zefl_AICTable.csv",sep = ",")

zefl.psi.ma<-modAvg(aic.tab=zefl_results,param="psi",index = 1:nrow(zefl_results$table),conf = 0.95,predict = F,global_mhi)
zefl.p.ma<-modAvg(aic.tab=zefl_results,param="p",index = 1:nrow(zefl_results$table),conf = 0.95,predict = F,global_mhi)

write.table(zefl.psi.ma,file="mhi_zefl_psi.csv",sep=",")
write.table(zefl.p.ma,file="mhi_zefl_p.csv",sep=",")

############################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/MHI_Species/ZEVE")
getwd()

zeve_count<-read.csv("ZEVE_count.csv")

zeve_count<-data.frame(zeve_count,row.names = 1)

zeve<-createPao(data=zeve_count,unitcov=hab,survcov=obs)

is.pao(zeve)

names(zeve)
class(zeve)

zeve$unitcov
zeve$survcov

mod1_zeve<-occMod(model=list(psi~1,p~1),data=zeve,type="so")
mod2_zeve<-occMod(model=list(psi~Lat,p~1),data=zeve,type="so")
mod3_zeve<-occMod(model=list(psi~Long,p~1),data=zeve,type="so")
mod4_zeve<-occMod(model=list(psi~Lat+Long,p~1),data=zeve,type="so")
mod5_zeve<-occMod(model=list(psi~Hab,p~1),data=zeve,type="so")
mod6_zeve<-occMod(model=list(psi~Hab+Depth,p~1),data=zeve,type="so")
mod7_zeve<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=zeve,type="so")
mod8_zeve<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=zeve,type="so")
mod9_zeve<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=zeve,type="so")
mod10_zeve<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=zeve,type="so")
mod11_zeve<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=zeve,type="so")
mod12_zeve<-occMod(model=list(psi~1,p~Effort),data=zeve,type="so")
mod13_zeve<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=zeve,type="so")
mod14_zeve<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=zeve,type="so")
mod15_zeve<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=zeve,type="so")
mod16_zeve<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=zeve,type="so")
mod17_zeve<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=zeve,type="so")
mod18_zeve<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=zeve,type="so")
mod19_zeve<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=zeve,type="so")
mod20_zeve<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=zeve,type="so")

zeve_models<-list(mod1_zeve,mod2_zeve,mod3_zeve,mod4_zeve,mod5_zeve,mod6_zeve,mod7_zeve,mod8_zeve,mod9_zeve,mod10_zeve,mod11_zeve,mod12_zeve,mod13_zeve,mod14_zeve,mod15_zeve,mod16_zeve,mod17_zeve,mod18_zeve,mod19_zeve,mod20_zeve)
zeve_results<-createAicTable(zeve_models)
summary(zeve_results)
capture.output(zeve_results,file="mhi_zeve.txt")

write.table((zeve_results[["table"]]),file = "mhi_zeve_AICTable.csv",sep = ",")

zeve.psi.ma<-modAvg(aic.tab=zeve_results,param="psi",index = 1:nrow(zeve_results$table),conf = 0.95,predict = F,global_mhi)
zeve.p.ma<-modAvg(aic.tab=zeve_results,param="p",index = 1:nrow(zeve_results$table),conf = 0.95,predict = F,global_mhi)

write.table(zeve.psi.ma,file="mhi_zeve_psi.csv",sep=",")
write.table(zeve.p.ma,file="mhi_zeve_p.csv",sep=",")

############################################################
