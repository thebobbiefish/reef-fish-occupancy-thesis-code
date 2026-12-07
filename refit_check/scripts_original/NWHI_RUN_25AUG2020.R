## =============================================================================
## Original thesis file copied from drive/code/NWHI_RUN_25AUG2020.R
## Purpose : Original NWHI occupancy-model run (habitat and observation covariates loaded interactively).
## Packages: library() calls were not found in the file; historical Windows paths and file.choose() are left as they were.
## Paths   : historical paths (for example file.choose() or C:/Users/...) are left as they were.
##           This copy was not rewritten to use THESIS_DIR.
##           This is a portable copy; the original file was not changed.
## =============================================================================
#######################  NWHI Run  ######################################


################## Load Covariants ####################################

######## Covariants are divided into 2 section ########
######## Habitat are conditions that do not change between surveys (ie substrate, depth, habitat type, location ##################
######## Observation is conditions that change between surveys (ie Effort, individual diver position, subjective data) ###########

hab<-read.csv(file.choose())
obs<-read.csv(file.choose())

View(hab)
View(obs)

## Change first column to names of sites ##

hab<-data.frame(hab,row.names = 1)
obs<-data.frame(obs,row.names = 1)

############### Once region specific covariants are loaded no need to repeat the above section repeatedly ############



######################################## Load species Specific Code  ####################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ABAB")
getwd()

abab_count<-read.csv("abab_count.csv")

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
capture.output(abab_results,file="nwhi_abab.txt")

write.table((abab_results[["table"]]),file = "nwhi_abab_AICTable.csv",sep = ",")

abab.psi.ma<-modAvg(aic.tab=abab_results,param="psi",index = 1:nrow(abab_results$table),conf = 0.95,predict = F,global_nwhi)
abab.p.ma<-modAvg(aic.tab=abab_results,param="p",index = 1:nrow(abab_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(abab.psi.ma,file="nwhi_abab_psi.csv",sep=",")
write.table(abab.p.ma,file="nwhi_abab_p.csv",sep=",")

####################################################################################################################

#############################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ABSO")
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
capture.output(abso_results,file="nwhi_abso.txt")

write.table((abso_results[["table"]]),file = "nwhi_abso_AICTable.csv",sep = ",")

abso.psi.ma<-modAvg(aic.tab=abso_results,param="psi",index = 1:nrow(abso_results$table),conf = 0.95,predict = F,global_nwhi)
abso.p.ma<-modAvg(aic.tab=abso_results,param="p",index = 1:nrow(abso_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(abso.psi.ma,file="nwhi_abso_psi.csv",sep=",")
write.table(abso.p.ma,file="nwhi_abso_p.csv",sep=",")

##################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ABVA")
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
capture.output(abva_results,file="nwhi_abva.txt")

write.table((abva_results[["table"]]),file = "nwhi_abva_AICTable.csv",sep = ",")

abva.psi.ma<-modAvg(aic.tab=abva_results,param="psi",index = 1:nrow(abva_results$table),conf = 0.95,predict = F,global_nwhi)
abva.p.ma<-modAvg(aic.tab=abva_results,param="p",index = 1:nrow(abva_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(abva.psi.ma,file="nwhi_abva_psi.csv",sep=",")
write.table(abva.p.ma,file="nwhi_abva_p.csv",sep=",")

####################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACAC")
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
capture.output(acac_results,file="nwhi_acac.txt")

write.table((acac_results[["table"]]),file = "nwhi_acac_AICTable.csv",sep = ",")

acac.psi.ma<-modAvg(aic.tab=acac_results,param="psi",index = 1:nrow(acac_results$table),conf = 0.95,predict = F,global_nwhi)
acac.p.ma<-modAvg(aic.tab=acac_results,param="p",index = 1:nrow(acac_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acac.psi.ma,file="nwhi_acac_psi.csv",sep=",")
write.table(acac.p.ma,file="nwhi_acac_p.csv",sep=",")

##########################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACAN")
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
capture.output(acan_results,file="nwhi_acan.txt")

write.table((acan_results[["table"]]),file = "nwhi_acan_AICTable.csv",sep = ",")

acan.psi.ma<-modAvg(aic.tab=acan_results,param="psi",index = 1:nrow(acan_results$table),conf = 0.95,predict = F,global_nwhi)
acan.p.ma<-modAvg(aic.tab=acan_results,param="p",index = 1:nrow(acan_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acan.psi.ma,file="nwhi_acan_psi.csv",sep=",")
write.table(acan.p.ma,file="nwhi_acan_p.csv",sep=",")

##################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACBL")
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
capture.output(acbl_results,file="nwhi_acbl.txt")

write.table((acbl_results[["table"]]),file = "nwhi_acbl_AICTable.csv",sep = ",")

acbl.psi.ma<-modAvg(aic.tab=acbl_results,param="psi",index = 1:nrow(acbl_results$table),conf = 0.95,predict = F,global_nwhi)
acbl.p.ma<-modAvg(aic.tab=acbl_results,param="p",index = 1:nrow(acbl_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acbl.psi.ma,file="nwhi_acbl_psi.csv",sep=",")
write.table(acbl.p.ma,file="nwhi_acbl_p.csv",sep=",")

#######################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACDU")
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
capture.output(acdu_results,file="nwhi_acdu.txt")

write.table((acdu_results[["table"]]),file = "nwhi_acdu_AICTable.csv",sep = ",")

acdu.psi.ma<-modAvg(aic.tab=acdu_results,param="psi",index = 1:nrow(acdu_results$table),conf = 0.95,predict = F,global_nwhi)
acdu.p.ma<-modAvg(aic.tab=acdu_results,param="p",index = 1:nrow(acdu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acdu.psi.ma,file="nwhi_acdu_psi.csv",sep=",")
write.table(acdu.p.ma,file="nwhi_acdu_p.csv",sep=",")

##################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACLE")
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
capture.output(acle_results,file="nwhi_acle.txt")

write.table((acle_results[["table"]]),file = "nwhi_acle_AICTable.csv",sep = ",")

acle.psi.ma<-modAvg(aic.tab=acle_results,param="psi",index = 1:nrow(acle_results$table),conf = 0.95,predict = F,global_nwhi)
acle.p.ma<-modAvg(aic.tab=acle_results,param="p",index = 1:nrow(acle_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acle.psi.ma,file="nwhi_acle_psi.csv",sep=",")
write.table(acle.p.ma,file="nwhi_acle_p.csv",sep=",")

#########################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACNC")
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
capture.output(acnc_results,file="nwhi_acnc.txt")

write.table((acnc_results[["table"]]),file = "nwhi_acnc_AICTable.csv",sep = ",")

acnc.psi.ma<-modAvg(aic.tab=acnc_results,param="psi",index = 1:nrow(acnc_results$table),conf = 0.95,predict = F,global_nwhi)
acnc.p.ma<-modAvg(aic.tab=acnc_results,param="p",index = 1:nrow(acnc_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acnc.psi.ma,file="nwhi_acnc_psi.csv",sep=",")
write.table(acnc.p.ma,file="nwhi_acnc_p.csv",sep=",")

#####################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACNF")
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
capture.output(acnf_results,file="nwhi_acnf.txt")

write.table((acnf_results[["table"]]),file = "nwhi_acnf_AICTable.csv",sep = ",")

acnf.psi.ma<-modAvg(aic.tab=acnf_results,param="psi",index = 1:nrow(acnf_results$table),conf = 0.95,predict = F,global_nwhi)
acnf.p.ma<-modAvg(aic.tab=acnf_results,param="p",index = 1:nrow(acnf_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acnf.psi.ma,file="nwhi_acnf_psi.csv",sep=",")
write.table(acnf.p.ma,file="nwhi_acnf_p.csv",sep=",")

##########################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACNR")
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
capture.output(acnr_results,file="nwhi_acnr.txt")

write.table((acnr_results[["table"]]),file = "nwhi_acnr_AICTable.csv",sep = ",")

acnr.psi.ma<-modAvg(aic.tab=acnr_results,param="psi",index = 1:nrow(acnr_results$table),conf = 0.95,predict = F,global_nwhi)
acnr.p.ma<-modAvg(aic.tab=acnr_results,param="p",index = 1:nrow(acnr_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acnr.psi.ma,file="nwhi_acnr_psi.csv",sep=",")
write.table(acnr.p.ma,file="nwhi_acnr_p.csv",sep=",")

##############################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACOL")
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
capture.output(acol_results,file="nwhi_acol.txt")

write.table((acol_results[["table"]]),file = "nwhi_acol_AICTable.csv",sep = ",")

acol.psi.ma<-modAvg(aic.tab=acol_results,param="psi",index = 1:nrow(acol_results$table),conf = 0.95,predict = F,global_nwhi)
acol.p.ma<-modAvg(aic.tab=acol_results,param="p",index = 1:nrow(acol_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acol.psi.ma,file="nwhi_acol_psi.csv",sep=",")
write.table(acol.p.ma,file="nwhi_acol_p.csv",sep=",")

###############################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACSO")
getwd()

acso_count<-read.csv("ACSO_count.csv")

acso_count<-data.frame(acso_count,row.names = 1)

acso<-createPao(data=acso_count,unitcov=hab,survcov=obs)

is.pao(acso)

names(acso)
class(acso)

acso$unitcov
acso$survcov

mod1_acso<-occMod(model=list(psi~1,p~1),data=acso,type="so")
mod2_acso<-occMod(model=list(psi~Lat,p~1),data=acso,type="so")
mod3_acso<-occMod(model=list(psi~Long,p~1),data=acso,type="so")
mod4_acso<-occMod(model=list(psi~Lat+Long,p~1),data=acso,type="so")
mod5_acso<-occMod(model=list(psi~Hab,p~1),data=acso,type="so")
mod6_acso<-occMod(model=list(psi~Hab+Depth,p~1),data=acso,type="so")
mod7_acso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acso,type="so")
mod8_acso<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acso,type="so")
mod9_acso<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acso,type="so")
mod10_acso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acso,type="so")
mod11_acso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acso,type="so")
mod12_acso<-occMod(model=list(psi~1,p~Effort),data=acso,type="so")
mod13_acso<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acso,type="so")
mod14_acso<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acso,type="so")
mod15_acso<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acso,type="so")
mod16_acso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acso,type="so")
mod17_acso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acso,type="so")
mod18_acso<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acso,type="so")
mod19_acso<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acso,type="so")
mod20_acso<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acso,type="so")

acso_models<-list(mod1_acso,mod2_acso,mod3_acso,mod4_acso,mod5_acso,mod6_acso,mod7_acso,mod8_acso,mod9_acso,mod10_acso,mod11_acso,mod12_acso,mod13_acso,mod14_acso,mod15_acso,mod16_acso,mod17_acso,mod18_acso,mod19_acso,mod20_acso)
acso_results<-createAicTable(acso_models)
summary(acso_results)
capture.output(acso_results,file="nwhi_acso.txt")

write.table((acso_results[["table"]]),file = "nwhi_acso_AICTable.csv",sep = ",")

acso.psi.ma<-modAvg(aic.tab=acso_results,param="psi",index = 1:nrow(acso_results$table),conf = 0.95,predict = F,global_nwhi)
acso.p.ma<-modAvg(aic.tab=acso_results,param="p",index = 1:nrow(acso_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acso.psi.ma,file="nwhi_acso_psi.csv",sep=",")
write.table(acso.p.ma,file="nwhi_acso_p.csv",sep=",")

#################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACSP")
getwd()

acsp_count<-read.csv("ACSP_count.csv")

acsp_count<-data.frame(acsp_count,row.names = 1)

acsp<-createPao(data=acsp_count,unitcov=hab,survcov=obs)

is.pao(acsp)

names(acsp)
class(acsp)

acsp$unitcov
acsp$survcov

mod1_acsp<-occMod(model=list(psi~1,p~1),data=acsp,type="so")
mod2_acsp<-occMod(model=list(psi~Lat,p~1),data=acsp,type="so")
mod3_acsp<-occMod(model=list(psi~Long,p~1),data=acsp,type="so")
mod4_acsp<-occMod(model=list(psi~Lat+Long,p~1),data=acsp,type="so")
mod5_acsp<-occMod(model=list(psi~Hab,p~1),data=acsp,type="so")
mod6_acsp<-occMod(model=list(psi~Hab+Depth,p~1),data=acsp,type="so")
mod7_acsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=acsp,type="so")
mod8_acsp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=acsp,type="so")
mod9_acsp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=acsp,type="so")
mod10_acsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acsp,type="so")
mod11_acsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acsp,type="so")
mod12_acsp<-occMod(model=list(psi~1,p~Effort),data=acsp,type="so")
mod13_acsp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acsp,type="so")
mod14_acsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=acsp,type="so")
mod15_acsp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=acsp,type="so")
mod16_acsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=acsp,type="so")
mod17_acsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=acsp,type="so")
mod18_acsp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=acsp,type="so")
mod19_acsp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=acsp,type="so")
mod20_acsp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=acsp,type="so")

acsp_models<-list(mod1_acsp,mod2_acsp,mod3_acsp,mod4_acsp,mod5_acsp,mod6_acsp,mod7_acsp,mod8_acsp,mod9_acsp,mod10_acsp,mod11_acsp,mod12_acsp,mod13_acsp,mod14_acsp,mod15_acsp,mod16_acsp,mod17_acsp,mod18_acsp,mod19_acsp,mod20_acsp)
acsp_results<-createAicTable(acsp_models)
summary(acsp_results)
capture.output(acsp_results,file="nwhi_acsp.txt")

write.table((acsp_results[["table"]]),file = "nwhi_acsp_AICTable.csv",sep = ",")

acsp.psi.ma<-modAvg(aic.tab=acsp_results,param="psi",index = 1:nrow(acsp_results$table),conf = 0.95,predict = F,global_nwhi)
acsp.p.ma<-modAvg(aic.tab=acsp_results,param="p",index = 1:nrow(acsp_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acsp.psi.ma,file="nwhi_acsp_psi.csv",sep=",")
write.table(acsp.p.ma,file="nwhi_acsp_p.csv",sep=",")

#########################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACTH")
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
capture.output(acth_results,file="nwhi_acth.txt")

write.table((acth_results[["table"]]),file = "nwhi_acth_AICTable.csv",sep = ",")

acth.psi.ma<-modAvg(aic.tab=acth_results,param="psi",index = 1:nrow(acth_results$table),conf = 0.95,predict = F,global_nwhi)
acth.p.ma<-modAvg(aic.tab=acth_results,param="p",index = 1:nrow(acth_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acth.psi.ma,file="nwhi_acth_psi.csv",sep=",")
write.table(acth.p.ma,file="nwhi_acth_p.csv",sep=",")

###########################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACTR")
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
capture.output(actr_results,file="nwhi_actr.txt")

write.table((actr_results[["table"]]),file = "nwhi_actr_AICTable.csv",sep = ",")

actr.psi.ma<-modAvg(aic.tab=actr_results,param="psi",index = 1:nrow(actr_results$table),conf = 0.95,predict = F,global_nwhi)
actr.p.ma<-modAvg(aic.tab=actr_results,param="p",index = 1:nrow(actr_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(actr.psi.ma,file="nwhi_actr_psi.csv",sep=",")
write.table(actr.p.ma,file="nwhi_actr_p.csv",sep=",")

##################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ACXA")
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
capture.output(acxa_results,file="nwhi_acxa.txt")

write.table((acxa_results[["table"]]),file = "nwhi_acxa_AICTable.csv",sep = ",")

acxa.psi.ma<-modAvg(aic.tab=acxa_results,param="psi",index = 1:nrow(acxa_results$table),conf = 0.95,predict = F,global_nwhi)
acxa.p.ma<-modAvg(aic.tab=acxa_results,param="p",index = 1:nrow(acxa_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(acxa.psi.ma,file="nwhi_acxa_psi.csv",sep=",")
write.table(acxa.p.ma,file="nwhi_acxa_p.csv",sep=",")

#######################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/AENA")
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
capture.output(aena_results,file="nwhi_aena.txt")

write.table((aena_results[["table"]]),file = "nwhi_aena_AICTable.csv",sep = ",")

aena.psi.ma<-modAvg(aic.tab=aena_results,param="psi",index = 1:nrow(aena_results$table),conf = 0.95,predict = F,global_nwhi)
aena.p.ma<-modAvg(aic.tab=aena_results,param="p",index = 1:nrow(aena_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(aena.psi.ma,file="nwhi_aena_psi.csv",sep=",")
write.table(aena.p.ma,file="nwhi_aena_p.csv",sep=",")


#############################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ALSC")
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
capture.output(alsc_results,file="nwhi_alsc.txt")

write.table((alsc_results[["table"]]),file = "nwhi_alsc_AICTable.csv",sep = ",")

alsc.psi.ma<-modAvg(aic.tab=alsc_results,param="psi",index = 1:nrow(alsc_results$table),conf = 0.95,predict = F,global_nwhi)
alsc.p.ma<-modAvg(aic.tab=alsc_results,param="p",index = 1:nrow(alsc_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(alsc.psi.ma,file="nwhi_alsc_psi.csv",sep=",")
write.table(alsc.p.ma,file="nwhi_alsc_p.csv",sep=",")

#########################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/AMBI")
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
capture.output(ambi_results,file="nwhi_ambi.txt")

write.table((ambi_results[["table"]]),file = "nwhi_ambi_AICTable.csv",sep = ",")

ambi.psi.ma<-modAvg(aic.tab=ambi_results,param="psi",index = 1:nrow(ambi_results$table),conf = 0.95,predict = F,global_nwhi)
ambi.p.ma<-modAvg(aic.tab=ambi_results,param="p",index = 1:nrow(ambi_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ambi.psi.ma,file="nwhi_ambi_psi.csv",sep=",")
write.table(ambi.p.ma,file="nwhi_ambi_p.csv",sep=",")

######################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ANCH")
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
capture.output(anch_results,file="nwhi_anch.txt")

write.table((anch_results[["table"]]),file = "nwhi_anch_AICTable.csv",sep = ",")

anch.psi.ma<-modAvg(aic.tab=anch_results,param="psi",index = 1:nrow(anch_results$table),conf = 0.95,predict = F,global_nwhi)
anch.p.ma<-modAvg(aic.tab=anch_results,param="p",index = 1:nrow(anch_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(anch.psi.ma,file="nwhi_anch_psi.csv",sep=",")
write.table(anch.p.ma,file="nwhi_anch_p.csv",sep=",")

#####################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ANCU")
getwd()

ancu_count<-read.csv(file.choose())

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
capture.output(ancu_results,file="nwhi_ancu.txt")

write.table((ancu_results[["table"]]),file = "nwhi_ancu_AICTable.csv",sep = ",")

ancu.psi.ma<-modAvg(aic.tab=ancu_results,param="psi",index = 1:nrow(ancu_results$table),conf = 0.95,predict = F,global_nwhi)
ancu.p.ma<-modAvg(aic.tab=ancu_results,param="p",index = 1:nrow(ancu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ancu.psi.ma,file="nwhi_ancu_psi.csv",sep=",")
write.table(ancu.p.ma,file="nwhi_ancu_p.csv",sep=",")

####################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/APAR")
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
capture.output(apar_results,file="nwhi_apar.txt")

write.table((apar_results[["table"]]),file = "nwhi_apar_AICTable.csv",sep = ",")

apar.psi.ma<-modAvg(aic.tab=apar_results,param="psi",index = 1:nrow(apar_results$table),conf = 0.95,predict = F,global_nwhi)
apar.p.ma<-modAvg(aic.tab=apar_results,param="p",index = 1:nrow(apar_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(apar.psi.ma,file="nwhi_apar_psi.csv",sep=",")
write.table(apar.p.ma,file="nwhi_apar_p.csv",sep=",")

##############################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/APFU")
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
capture.output(apfu_results,file="nwhi_apfu.txt")

write.table((apfu_results[["table"]]),file = "nwhi_apfu_AICTable.csv",sep = ",")

apfu.psi.ma<-modAvg(aic.tab=apfu_results,param="psi",index = 1:nrow(apfu_results$table),conf = 0.95,predict = F,global_nwhi)
apfu.p.ma<-modAvg(aic.tab=apfu_results,param="p",index = 1:nrow(apfu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(apfu.psi.ma,file="nwhi_apfu_psi.csv",sep=",")
write.table(apfu.p.ma,file="nwhi_apfu_p.csv",sep=",")

#############################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/APKA")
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
capture.output(apka_results,file="nwhi_apka.txt")

write.table((apka_results[["table"]]),file = "nwhi_apka_AICTable.csv",sep = ",")

apka.psi.ma<-modAvg(aic.tab=apka_results,param="psi",index = 1:nrow(apka_results$table),conf = 0.95,predict = F,global_nwhi)
apka.p.ma<-modAvg(aic.tab=apka_results,param="p",index = 1:nrow(apka_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(apka.psi.ma,file="nwhi_apka_psi.csv",sep=",")
write.table(apka.p.ma,file="nwhi_apka_p.csv",sep=",")

###############################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/APMA")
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
capture.output(apma_results,file="nwhi_apma.txt")

write.table((apma_results[["table"]]),file = "nwhi_apma_AICTable.csv",sep = ",")

apma.psi.ma<-modAvg(aic.tab=apma_results,param="psi",index = 1:nrow(apma_results$table),conf = 0.95,predict = F,global_nwhi)
apma.p.ma<-modAvg(aic.tab=apma_results,param="p",index = 1:nrow(apma_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(apma.psi.ma,file="nwhi_apma_psi.csv",sep=",")
write.table(apma.p.ma,file="nwhi_apma_p.csv",sep=",")

###########################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/APSP")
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
capture.output(apsp_results,file="nwhi_apsp.txt")

write.table((apsp_results[["table"]]),file = "nwhi_apsp_AICTable.csv",sep = ",")

apsp.psi.ma<-modAvg(aic.tab=apsp_results,param="psi",index = 1:nrow(apsp_results$table),conf = 0.95,predict = F,global_nwhi)
apsp.p.ma<-modAvg(aic.tab=apsp_results,param="p",index = 1:nrow(apsp_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(apsp.psi.ma,file="nwhi_apsp_psi.csv",sep=",")
write.table(apsp.p.ma,file="nwhi_apsp_p.csv",sep=",")

###################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/APVI")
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
capture.output(apvi_results,file="nwhi_apvi.txt")

write.table((apvi_results[["table"]]),file = "nwhi_apvi_AICTable.csv",sep = ",")

apvi.psi.ma<-modAvg(aic.tab=apvi_results,param="psi",index = 1:nrow(apvi_results$table),conf = 0.95,predict = F,global_nwhi)
apvi.p.ma<-modAvg(aic.tab=apvi_results,param="p",index = 1:nrow(apvi_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(apvi.psi.ma,file="nwhi_apvi_psi.csv",sep=",")
write.table(apvi.p.ma,file="nwhi_apvi_p.csv",sep=",")

#############################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ARHI")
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
capture.output(arhi_results,file="nwhi_arhi.txt")

write.table((arhi_results[["table"]]),file = "nwhi_arhi_AICTable.csv",sep = ",")

arhi.psi.ma<-modAvg(aic.tab=arhi_results,param="psi",index = 1:nrow(arhi_results$table),conf = 0.95,predict = F,global_nwhi)
arhi.p.ma<-modAvg(aic.tab=arhi_results,param="p",index = 1:nrow(arhi_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(arhi.psi.ma,file="nwhi_arhi_psi.csv",sep=",")
write.table(arhi.p.ma,file="nwhi_arhi_p.csv",sep=",")

#############################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ARME")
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
capture.output(arme_results,file="nwhi_arme.txt")

write.table((arme_results[["table"]]),file = "nwhi_arme_AICTable.csv",sep = ",")

arme.psi.ma<-modAvg(aic.tab=arme_results,param="psi",index = 1:nrow(arme_results$table),conf = 0.95,predict = F,global_nwhi)
arme.p.ma<-modAvg(aic.tab=arme_results,param="p",index = 1:nrow(arme_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(arme.psi.ma,file="nwhi_arme_psi.csv",sep=",")
write.table(arme.p.ma,file="nwhi_arme_p.csv",sep=",")

###################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ATIN")
getwd()

atin_count<-read.csv("ATIN_count.csv")

atin_count<-data.frame(atin_count,row.names = 1)

atin<-createPao(data=atin_count,unitcov=hab,survcov=obs)

is.pao(atin)

names(atin)
class(atin)

atin$unitcov
atin$survcov

mod1_atin<-occMod(model=list(psi~1,p~1),data=atin,type="so")
mod2_atin<-occMod(model=list(psi~Lat,p~1),data=atin,type="so")
mod3_atin<-occMod(model=list(psi~Long,p~1),data=atin,type="so")
mod4_atin<-occMod(model=list(psi~Lat+Long,p~1),data=atin,type="so")
mod5_atin<-occMod(model=list(psi~Hab,p~1),data=atin,type="so")
mod6_atin<-occMod(model=list(psi~Hab+Depth,p~1),data=atin,type="so")
mod7_atin<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=atin,type="so")
mod8_atin<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=atin,type="so")
mod9_atin<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=atin,type="so")
mod10_atin<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=atin,type="so")
mod11_atin<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=atin,type="so")
mod12_atin<-occMod(model=list(psi~1,p~Effort),data=atin,type="so")
mod13_atin<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=atin,type="so")
mod14_atin<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=atin,type="so")
mod15_atin<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=atin,type="so")
mod16_atin<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=atin,type="so")
mod17_atin<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=atin,type="so")
mod18_atin<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=atin,type="so")
mod19_atin<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=atin,type="so")
mod20_atin<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=atin,type="so")

atin_models<-list(mod1_atin,mod2_atin,mod3_atin,mod4_atin,mod5_atin,mod6_atin,mod7_atin,mod8_atin,mod9_atin,mod10_atin,mod11_atin,mod12_atin,mod13_atin,mod14_atin,mod15_atin,mod16_atin,mod17_atin,mod18_atin,mod19_atin,mod20_atin)
atin_results<-createAicTable(atin_models)
summary(atin_results)
capture.output(atin_results,file="nwhi_atin.txt")

write.table((atin_results[["table"]]),file = "nwhi_atin_AICTable.csv",sep = ",")

atin.psi.ma<-modAvg(aic.tab=atin_results,param="psi",index = 1:nrow(atin_results$table),conf = 0.95,predict = F,global_nwhi)
atin.p.ma<-modAvg(aic.tab=atin_results,param="p",index = 1:nrow(atin_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(atin.psi.ma,file="nwhi_atin_psi.csv",sep=",")
write.table(atin.p.ma,file="nwhi_atin_p.csv",sep=",")

####################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/AUCH")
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
capture.output(auch_results,file="nwhi_auch.txt")

write.table((auch_results[["table"]]),file = "nwhi_auch_AICTable.csv",sep = ",")

auch.psi.ma<-modAvg(aic.tab=auch_results,param="psi",index = 1:nrow(auch_results$table),conf = 0.95,predict = F,global_nwhi)
auch.p.ma<-modAvg(aic.tab=auch_results,param="p",index = 1:nrow(auch_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(auch.psi.ma,file="nwhi_auch_psi.csv",sep=",")
write.table(auch.p.ma,file="nwhi_auch_p.csv",sep=",")

#############################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/BLEN")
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
capture.output(blen_results,file="nwhi_blen.txt")

write.table((blen_results[["table"]]),file = "nwhi_blen_AICTable.csv",sep = ",")

blen.psi.ma<-modAvg(aic.tab=blen_results,param="psi",index = 1:nrow(blen_results$table),conf = 0.95,predict = F,global_nwhi)
blen.p.ma<-modAvg(aic.tab=blen_results,param="p",index = 1:nrow(blen_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(blen.psi.ma,file="nwhi_blen_psi.csv",sep=",")
write.table(blen.p.ma,file="nwhi_blen_p.csv",sep=",")

###################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/BOBI")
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
capture.output(bobi_results,file="nwhi_bobi.txt")

write.table((bobi_results[["table"]]),file = "nwhi_bobi_AICTable.csv",sep = ",")

bobi.psi.ma<-modAvg(aic.tab=bobi_results,param="psi",index = 1:nrow(bobi_results$table),conf = 0.95,predict = F,global_nwhi)
bobi.p.ma<-modAvg(aic.tab=bobi_results,param="p",index = 1:nrow(bobi_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(bobi.psi.ma,file="nwhi_bobi_psi.csv",sep=",")
write.table(bobi.p.ma,file="nwhi_bobi_p.csv",sep=",")

###################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/BOSA")
getwd()

bosa_count<-read.csv("BOSA_count.csv")

bosa_count<-data.frame(bosa_count,row.names = 1)

bosa<-createPao(data=bosa_count,unitcov=hab,survcov=obs)

is.pao(bosa)

names(bosa)
class(bosa)

bosa$unitcov
bosa$survcov

mod1_bosa<-occMod(model=list(psi~1,p~1),data=bosa,type="so")
mod2_bosa<-occMod(model=list(psi~Lat,p~1),data=bosa,type="so")
mod3_bosa<-occMod(model=list(psi~Long,p~1),data=bosa,type="so")
mod4_bosa<-occMod(model=list(psi~Lat+Long,p~1),data=bosa,type="so")
mod5_bosa<-occMod(model=list(psi~Hab,p~1),data=bosa,type="so")
mod6_bosa<-occMod(model=list(psi~Hab+Depth,p~1),data=bosa,type="so")
mod7_bosa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=bosa,type="so")
mod8_bosa<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=bosa,type="so")
mod9_bosa<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=bosa,type="so")
mod10_bosa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=bosa,type="so")
mod11_bosa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=bosa,type="so")
mod12_bosa<-occMod(model=list(psi~1,p~Effort),data=bosa,type="so")
mod13_bosa<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=bosa,type="so")
mod14_bosa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=bosa,type="so")
mod15_bosa<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=bosa,type="so")
mod16_bosa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=bosa,type="so")
mod17_bosa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=bosa,type="so")
mod18_bosa<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=bosa,type="so")
mod19_bosa<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=bosa,type="so")
mod20_bosa<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=bosa,type="so")

bosa_models<-list(mod1_bosa,mod2_bosa,mod3_bosa,mod4_bosa,mod5_bosa,mod6_bosa,mod7_bosa,mod8_bosa,mod9_bosa,mod10_bosa,mod11_bosa,mod12_bosa,mod13_bosa,mod14_bosa,mod15_bosa,mod16_bosa,mod17_bosa,mod18_bosa,mod19_bosa,mod20_bosa)
bosa_results<-createAicTable(bosa_models)
summary(bosa_results)
capture.output(bosa_results,file="nwhi_bosa.txt")

write.table((bosa_results[["table"]]),file = "nwhi_bosa_AICTable.csv",sep = ",")

bosa.psi.ma<-modAvg(aic.tab=bosa_results,param="psi",index = 1:nrow(bosa_results$table),conf = 0.95,predict = F,global_nwhi)
bosa.p.ma<-modAvg(aic.tab=bosa_results,param="p",index = 1:nrow(bosa_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(bosa.psi.ma,file="nwhi_bosa_psi.csv",sep=",")
write.table(bosa.p.ma,file="nwhi_bosa_p.csv",sep=",")

############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAAB")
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
capture.output(caab_results,file="nwhi_caab.txt")

write.table((caab_results[["table"]]),file = "nwhi_caab_AICTable.csv",sep = ",")

caab.psi.ma<-modAvg(aic.tab=caab_results,param="psi",index = 1:nrow(caab_results$table),conf = 0.95,predict = F,global_nwhi)
caab.p.ma<-modAvg(aic.tab=caab_results,param="p",index = 1:nrow(caab_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caab.psi.ma,file="nwhi_caab_psi.csv",sep=",")
write.table(caab.p.ma,file="nwhi_caab_p.csv",sep=",")

#####################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAAM")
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
capture.output(caam_results,file="nwhi_caam.txt")

write.table((caam_results[["table"]]),file = "nwhi_caam_AICTable.csv",sep = ",")

caam.psi.ma<-modAvg(aic.tab=caam_results,param="psi",index = 1:nrow(caam_results$table),conf = 0.95,predict = F,global_nwhi)
caam.p.ma<-modAvg(aic.tab=caam_results,param="p",index = 1:nrow(caam_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caam.psi.ma,file="nwhi_caam_psi.csv",sep=",")
write.table(caam.p.ma,file="nwhi_caam_p.csv",sep=",")

#########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CACA")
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
capture.output(caca_results,file="nwhi_caca.txt")

write.table((caca_results[["table"]]),file = "nwhi_caca_AICTable.csv",sep = ",")

caca.psi.ma<-modAvg(aic.tab=caca_results,param="psi",index = 1:nrow(caca_results$table),conf = 0.95,predict = F,global_nwhi)
caca.p.ma<-modAvg(aic.tab=caca_results,param="p",index = 1:nrow(caca_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caca.psi.ma,file="nwhi_caca_psi.csv",sep=",")
write.table(caca.p.ma,file="nwhi_caca_p.csv",sep=",")

#######################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CACO")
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
capture.output(caco_results,file="nwhi_caco.txt")

write.table((caco_results[["table"]]),file = "nwhi_caco_AICTable.csv",sep = ",")

caco.psi.ma<-modAvg(aic.tab=caco_results,param="psi",index = 1:nrow(caco_results$table),conf = 0.95,predict = F,global_nwhi)
caco.p.ma<-modAvg(aic.tab=caco_results,param="p",index = 1:nrow(caco_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caco.psi.ma,file="nwhi_caco_psi.csv",sep=",")
write.table(caco.p.ma,file="nwhi_caco_p.csv",sep=",")

####################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CADU")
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
capture.output(cadu_results,file="nwhi_cadu.txt")

write.table((cadu_results[["table"]]),file = "nwhi_cadu_AICTable.csv",sep = ",")

cadu.psi.ma<-modAvg(aic.tab=cadu_results,param="psi",index = 1:nrow(cadu_results$table),conf = 0.95,predict = F,global_nwhi)
cadu.p.ma<-modAvg(aic.tab=cadu_results,param="p",index = 1:nrow(cadu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cadu.psi.ma,file="nwhi_cadu_psi.csv",sep=",")
write.table(cadu.p.ma,file="nwhi_cadu_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAFE")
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
capture.output(cafe_results,file="nwhi_cafe.txt")

write.table((cafe_results[["table"]]),file = "nwhi_cafe_AICTable.csv",sep = ",")

cafe.psi.ma<-modAvg(aic.tab=cafe_results,param="psi",index = 1:nrow(cafe_results$table),conf = 0.95,predict = F,global_nwhi)
cafe.p.ma<-modAvg(aic.tab=cafe_results,param="p",index = 1:nrow(cafe_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cafe.psi.ma,file="nwhi_cafe_psi.csv",sep=",")
write.table(cafe.p.ma,file="nwhi_cafe_p.csv",sep=",")

#########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAGA")
getwd()

caga_count<-read.csv("CAGA_count.csv")

caga_count<-data.frame(caga_count,row.names = 1)

caga<-createPao(data=caga_count,unitcov=hab,survcov=obs)

is.pao(caga)

names(caga)
class(caga)

caga$unitcov
caga$survcov

mod1_caga<-occMod(model=list(psi~1,p~1),data=caga,type="so")
mod2_caga<-occMod(model=list(psi~Lat,p~1),data=caga,type="so")
mod3_caga<-occMod(model=list(psi~Long,p~1),data=caga,type="so")
mod4_caga<-occMod(model=list(psi~Lat+Long,p~1),data=caga,type="so")
mod5_caga<-occMod(model=list(psi~Hab,p~1),data=caga,type="so")
mod6_caga<-occMod(model=list(psi~Hab+Depth,p~1),data=caga,type="so")
mod7_caga<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=caga,type="so")
mod8_caga<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=caga,type="so")
mod9_caga<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=caga,type="so")
mod10_caga<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caga,type="so")
mod11_caga<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caga,type="so")
mod12_caga<-occMod(model=list(psi~1,p~Effort),data=caga,type="so")
mod13_caga<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caga,type="so")
mod14_caga<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=caga,type="so")
mod15_caga<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=caga,type="so")
mod16_caga<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=caga,type="so")
mod17_caga<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=caga,type="so")
mod18_caga<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=caga,type="so")
mod19_caga<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=caga,type="so")
mod20_caga<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=caga,type="so")

caga_models<-list(mod1_caga,mod2_caga,mod3_caga,mod4_caga,mod5_caga,mod6_caga,mod7_caga,mod8_caga,mod9_caga,mod10_caga,mod11_caga,mod12_caga,mod13_caga,mod14_caga,mod15_caga,mod16_caga,mod17_caga,mod18_caga,mod19_caga,mod20_caga)
caga_results<-createAicTable(caga_models)
summary(caga_results)
capture.output(caga_results,file="nwhi_caga.txt")

write.table((caga_results[["table"]]),file = "nwhi_caga_AICTable.csv",sep = ",")

caga.psi.ma<-modAvg(aic.tab=caga_results,param="psi",index = 1:nrow(caga_results$table),conf = 0.95,predict = F,global_nwhi)
caga.p.ma<-modAvg(aic.tab=caga_results,param="p",index = 1:nrow(caga_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caga.psi.ma,file="nwhi_caga_psi.csv",sep=",")
write.table(caga.p.ma,file="nwhi_caga_p.csv",sep=",")

###############################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAIG")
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
capture.output(caig_results,file="nwhi_caig.txt")

write.table((caig_results[["table"]]),file = "nwhi_caig_AICTable.csv",sep = ",")

caig.psi.ma<-modAvg(aic.tab=caig_results,param="psi",index = 1:nrow(caig_results$table),conf = 0.95,predict = F,global_nwhi)
caig.p.ma<-modAvg(aic.tab=caig_results,param="p",index = 1:nrow(caig_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caig.psi.ma,file="nwhi_caig_psi.csv",sep=",")
write.table(caig.p.ma,file="nwhi_caig_p.csv",sep=",")

##################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAJA")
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
capture.output(caja_results,file="nwhi_caja.txt")

write.table((caja_results[["table"]]),file = "nwhi_caja_AICTable.csv",sep = ",")

caja.psi.ma<-modAvg(aic.tab=caja_results,param="psi",index = 1:nrow(caja_results$table),conf = 0.95,predict = F,global_nwhi)
caja.p.ma<-modAvg(aic.tab=caja_results,param="p",index = 1:nrow(caja_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caja.psi.ma,file="nwhi_caja_psi.csv",sep=",")
write.table(caja.p.ma,file="nwhi_caja_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CALU")
getwd()

calu_count<-read.csv("CALU_count.csv")

calu_count<-data.frame(calu_count,row.names = 1)

calu<-createPao(data=calu_count,unitcov=hab,survcov=obs)

is.pao(calu)

names(calu)
class(calu)

calu$unitcov
calu$survcov

mod1_calu<-occMod(model=list(psi~1,p~1),data=calu,type="so")
mod2_calu<-occMod(model=list(psi~Lat,p~1),data=calu,type="so")
mod3_calu<-occMod(model=list(psi~Long,p~1),data=calu,type="so")
mod4_calu<-occMod(model=list(psi~Lat+Long,p~1),data=calu,type="so")
mod5_calu<-occMod(model=list(psi~Hab,p~1),data=calu,type="so")
mod6_calu<-occMod(model=list(psi~Hab+Depth,p~1),data=calu,type="so")
mod7_calu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=calu,type="so")
mod8_calu<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=calu,type="so")
mod9_calu<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=calu,type="so")
mod10_calu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=calu,type="so")
mod11_calu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=calu,type="so")
mod12_calu<-occMod(model=list(psi~1,p~Effort),data=calu,type="so")
mod13_calu<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=calu,type="so")
mod14_calu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=calu,type="so")
mod15_calu<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=calu,type="so")
mod16_calu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=calu,type="so")
mod17_calu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=calu,type="so")
mod18_calu<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=calu,type="so")
mod19_calu<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=calu,type="so")
mod20_calu<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=calu,type="so")

calu_models<-list(mod1_calu,mod2_calu,mod3_calu,mod4_calu,mod5_calu,mod6_calu,mod7_calu,mod8_calu,mod9_calu,mod10_calu,mod11_calu,mod12_calu,mod13_calu,mod14_calu,mod15_calu,mod16_calu,mod17_calu,mod18_calu,mod19_calu,mod20_calu)
calu_results<-createAicTable(calu_models)
summary(calu_results)
capture.output(calu_results,file="nwhi_calu.txt")

write.table((calu_results[["table"]]),file = "nwhi_calu_AICTable.csv",sep = ",")

calu.psi.ma<-modAvg(aic.tab=calu_results,param="psi",index = 1:nrow(calu_results$table),conf = 0.95,predict = F,global_nwhi)
calu.p.ma<-modAvg(aic.tab=calu_results,param="p",index = 1:nrow(calu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(calu.psi.ma,file="nwhi_calu_psi.csv",sep=",")
write.table(calu.p.ma,file="nwhi_calu_p.csv",sep=",")

#####################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAME")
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
capture.output(came_results,file="nwhi_came.txt")

write.table((came_results[["table"]]),file = "nwhi_came_AICTable.csv",sep = ",")

came.psi.ma<-modAvg(aic.tab=came_results,param="psi",index = 1:nrow(came_results$table),conf = 0.95,predict = F,global_nwhi)
came.p.ma<-modAvg(aic.tab=came_results,param="p",index = 1:nrow(came_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(came.psi.ma,file="nwhi_came_psi.csv",sep=",")
write.table(came.p.ma,file="nwhi_came_p.csv",sep=",")

########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAOR")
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
capture.output(caor_results,file="nwhi_caor.txt")

write.table((caor_results[["table"]]),file = "nwhi_caor_AICTable.csv",sep = ",")

caor.psi.ma<-modAvg(aic.tab=caor_results,param="psi",index = 1:nrow(caor_results$table),conf = 0.95,predict = F,global_nwhi)
caor.p.ma<-modAvg(aic.tab=caor_results,param="p",index = 1:nrow(caor_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caor.psi.ma,file="nwhi_caor_psi.csv",sep=",")
write.table(caor.p.ma,file="nwhi_caor_p.csv",sep=",")

####################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CARD")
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
capture.output(card_results,file="nwhi_card.txt")

write.table((card_results[["table"]]),file = "nwhi_card_AICTable.csv",sep = ",")

card.psi.ma<-modAvg(aic.tab=card_results,param="psi",index = 1:nrow(card_results$table),conf = 0.95,predict = F,global_nwhi)
card.p.ma<-modAvg(aic.tab=card_results,param="p",index = 1:nrow(card_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(card.psi.ma,file="nwhi_card_psi.csv",sep=",")
write.table(card.p.ma,file="nwhi_card_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CARI")
getwd()

cari_count<-read.csv("CARI_count.csv")

cari_count<-data.frame(cari_count,row.names = 1)

cari<-createPao(data=cari_count,unitcov=hab,survcov=obs)

is.pao(cari)

names(cari)
class(cari)

cari$unitcov
cari$survcov

mod1_cari<-occMod(model=list(psi~1,p~1),data=cari,type="so")
mod2_cari<-occMod(model=list(psi~Lat,p~1),data=cari,type="so")
mod3_cari<-occMod(model=list(psi~Long,p~1),data=cari,type="so")
mod4_cari<-occMod(model=list(psi~Lat+Long,p~1),data=cari,type="so")
mod5_cari<-occMod(model=list(psi~Hab,p~1),data=cari,type="so")
mod6_cari<-occMod(model=list(psi~Hab+Depth,p~1),data=cari,type="so")
mod7_cari<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cari,type="so")
mod8_cari<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cari,type="so")
mod9_cari<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cari,type="so")
mod10_cari<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cari,type="so")
mod11_cari<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cari,type="so")
mod12_cari<-occMod(model=list(psi~1,p~Effort),data=cari,type="so")
mod13_cari<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cari,type="so")
mod14_cari<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cari,type="so")
mod15_cari<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cari,type="so")
mod16_cari<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cari,type="so")
mod17_cari<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cari,type="so")
mod18_cari<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cari,type="so")
mod19_cari<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cari,type="so")
mod20_cari<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cari,type="so")

cari_models<-list(mod1_cari,mod2_cari,mod3_cari,mod4_cari,mod5_cari,mod6_cari,mod7_cari,mod8_cari,mod9_cari,mod10_cari,mod11_cari,mod12_cari,mod13_cari,mod14_cari,mod15_cari,mod16_cari,mod17_cari,mod18_cari,mod19_cari,mod20_cari)
cari_results<-createAicTable(cari_models)
summary(cari_results)
capture.output(cari_results,file="nwhi_cari.txt")

write.table((cari_results[["table"]]),file = "nwhi_cari_AICTable.csv",sep = ",")

cari.psi.ma<-modAvg(aic.tab=cari_results,param="psi",index = 1:nrow(cari_results$table),conf = 0.95,predict = F,global_nwhi)
cari.p.ma<-modAvg(aic.tab=cari_results,param="p",index = 1:nrow(cari_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cari.psi.ma,file="nwhi_cari_psi.csv",sep=",")
write.table(cari.p.ma,file="nwhi_cari_p.csv",sep=",")

################################################################################################################################################################################################################# 

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CASA")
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
capture.output(casa_results,file="nwhi_casa.txt")

write.table((casa_results[["table"]]),file = "nwhi_casa_AICTable.csv",sep = ",")

casa.psi.ma<-modAvg(aic.tab=casa_results,param="psi",index = 1:nrow(casa_results$table),conf = 0.95,predict = F,global_nwhi)
casa.p.ma<-modAvg(aic.tab=casa_results,param="p",index = 1:nrow(casa_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(casa.psi.ma,file="nwhi_casa_psi.csv",sep=",")
write.table(casa.p.ma,file="nwhi_casa_p.csv",sep=",")

######################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CASE")
getwd()

case_count<-read.csv("CASE_count.csv")

case_count<-data.frame(case_count,row.names = 1)

case<-createPao(data=case_count,unitcov=hab,survcov=obs)

is.pao(case)

names(case)
class(case)

case$unitcov
case$survcov

mod1_case<-occMod(model=list(psi~1,p~1),data=case,type="so")
mod2_case<-occMod(model=list(psi~Lat,p~1),data=case,type="so")
mod3_case<-occMod(model=list(psi~Long,p~1),data=case,type="so")
mod4_case<-occMod(model=list(psi~Lat+Long,p~1),data=case,type="so")
mod5_case<-occMod(model=list(psi~Hab,p~1),data=case,type="so")
mod6_case<-occMod(model=list(psi~Hab+Depth,p~1),data=case,type="so")
mod7_case<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=case,type="so")
mod8_case<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=case,type="so")
mod9_case<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=case,type="so")
mod10_case<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=case,type="so")
mod11_case<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=case,type="so")
mod12_case<-occMod(model=list(psi~1,p~Effort),data=case,type="so")
mod13_case<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=case,type="so")
mod14_case<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=case,type="so")
mod15_case<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=case,type="so")
mod16_case<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=case,type="so")
mod17_case<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=case,type="so")
mod18_case<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=case,type="so")
mod19_case<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=case,type="so")
mod20_case<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=case,type="so")

case_models<-list(mod1_case,mod2_case,mod3_case,mod4_case,mod5_case,mod6_case,mod7_case,mod8_case,mod9_case,mod10_case,mod11_case,mod12_case,mod13_case,mod14_case,mod15_case,mod16_case,mod17_case,mod18_case,mod19_case,mod20_case)
case_results<-createAicTable(case_models)
summary(case_results)
capture.output(case_results,file="nwhi_case.txt")

write.table((case_results[["table"]]),file = "nwhi_case_AICTable.csv",sep = ",")

case.psi.ma<-modAvg(aic.tab=case_results,param="psi",index = 1:nrow(case_results$table),conf = 0.95,predict = F,global_nwhi)
case.p.ma<-modAvg(aic.tab=case_results,param="p",index = 1:nrow(case_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(case.psi.ma,file="nwhi_case_psi.csv",sep=",")
write.table(case.p.ma,file="nwhi_case_p.csv",sep=",")

#############################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CATY")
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
capture.output(caty_results,file="nwhi_caty.txt")

write.table((caty_results[["table"]]),file = "nwhi_caty_AICTable.csv",sep = ",")

caty.psi.ma<-modAvg(aic.tab=caty_results,param="psi",index = 1:nrow(caty_results$table),conf = 0.95,predict = F,global_nwhi)
caty.p.ma<-modAvg(aic.tab=caty_results,param="p",index = 1:nrow(caty_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(caty.psi.ma,file="nwhi_caty_psi.csv",sep=",")
write.table(caty.p.ma,file="nwhi_caty_p.csv",sep=",")

####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAVA")
getwd()

cava_count<-read.csv("CAVA_count.csv")

cava_count<-data.frame(cava_count,row.names = 1)

cava<-createPao(data=cava_count,unitcov=hab,survcov=obs)

is.pao(cava)

names(cava)
class(cava)

cava$unitcov
cava$survcov

mod1_cava<-occMod(model=list(psi~1,p~1),data=cava,type="so")
mod2_cava<-occMod(model=list(psi~Lat,p~1),data=cava,type="so")
mod3_cava<-occMod(model=list(psi~Long,p~1),data=cava,type="so")
mod4_cava<-occMod(model=list(psi~Lat+Long,p~1),data=cava,type="so")
mod5_cava<-occMod(model=list(psi~Hab,p~1),data=cava,type="so")
mod6_cava<-occMod(model=list(psi~Hab+Depth,p~1),data=cava,type="so")
mod7_cava<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cava,type="so")
mod8_cava<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cava,type="so")
mod9_cava<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cava,type="so")
mod10_cava<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cava,type="so")
mod11_cava<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cava,type="so")
mod12_cava<-occMod(model=list(psi~1,p~Effort),data=cava,type="so")
mod13_cava<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cava,type="so")
mod14_cava<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cava,type="so")
mod15_cava<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cava,type="so")
mod16_cava<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cava,type="so")
mod17_cava<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cava,type="so")
mod18_cava<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cava,type="so")
mod19_cava<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cava,type="so")
mod20_cava<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cava,type="so")

cava_models<-list(mod1_cava,mod2_cava,mod3_cava,mod4_cava,mod5_cava,mod6_cava,mod7_cava,mod8_cava,mod9_cava,mod10_cava,mod11_cava,mod12_cava,mod13_cava,mod14_cava,mod15_cava,mod16_cava,mod17_cava,mod18_cava,mod19_cava,mod20_cava)
cava_results<-createAicTable(cava_models)
summary(cava_results)
capture.output(cava_results,file="nwhi_cava.txt")

write.table((cava_results[["table"]]),file = "nwhi_cava_AICTable.csv",sep = ",")

cava.psi.ma<-modAvg(aic.tab=cava_results,param="psi",index = 1:nrow(cava_results$table),conf = 0.95,predict = F,global_nwhi)
cava.p.ma<-modAvg(aic.tab=cava_results,param="p",index = 1:nrow(cava_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cava.psi.ma,file="nwhi_cava_psi.csv",sep=",")
write.table(cava.p.ma,file="nwhi_cava_p.csv",sep=",")

########################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAVE")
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
capture.output(cave_results,file="nwhi_cave.txt")

write.table((cave_results[["table"]]),file = "nwhi_cave_AICTable.csv",sep = ",")

cave.psi.ma<-modAvg(aic.tab=cave_results,param="psi",index = 1:nrow(cave_results$table),conf = 0.95,predict = F,global_nwhi)
cave.p.ma<-modAvg(aic.tab=cave_results,param="p",index = 1:nrow(cave_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cave.psi.ma,file="nwhi_cave_psi.csv",sep=",")
write.table(cave.p.ma,file="nwhi_cave_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CAZO")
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
capture.output(cazo_results,file="nwhi_cazo.txt")

write.table((cazo_results[["table"]]),file = "nwhi_cazo_AICTable.csv",sep = ",")

cazo.psi.ma<-modAvg(aic.tab=cazo_results,param="psi",index = 1:nrow(cazo_results$table),conf = 0.95,predict = F,global_nwhi)
cazo.p.ma<-modAvg(aic.tab=cazo_results,param="p",index = 1:nrow(cazo_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cazo.psi.ma,file="nwhi_cazo_psi.csv",sep=",")
write.table(cazo.p.ma,file="nwhi_cazo_p.csv",sep=",")

###################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CEAR")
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
capture.output(cear_results,file="nwhi_cear.txt")

write.table((cear_results[["table"]]),file = "nwhi_cear_AICTable.csv",sep = ",")

cear.psi.ma<-modAvg(aic.tab=cear_results,param="psi",index = 1:nrow(cear_results$table),conf = 0.95,predict = F,global_nwhi)
cear.p.ma<-modAvg(aic.tab=cear_results,param="p",index = 1:nrow(cear_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cear.psi.ma,file="nwhi_cear_psi.csv",sep=",")
write.table(cear.p.ma,file="nwhi_cear_p.csv",sep=",")

################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CEFI")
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
capture.output(cefi_results,file="nwhi_cefi.txt")

write.table((cefi_results[["table"]]),file = "nwhi_cefi_AICTable.csv",sep = ",")

cefi.psi.ma<-modAvg(aic.tab=cefi_results,param="psi",index = 1:nrow(cefi_results$table),conf = 0.95,predict = F,global_nwhi)
cefi.p.ma<-modAvg(aic.tab=cefi_results,param="p",index = 1:nrow(cefi_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cefi.psi.ma,file="nwhi_cefi_psi.csv",sep=",")
write.table(cefi.p.ma,file="nwhi_cefi_p.csv",sep=",")

########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CEFL")
getwd()

cefl_count<-read.csv("CEFL_count.csv")

cefl_count<-data.frame(cefl_count,row.names = 1)

cefl<-createPao(data=cefl_count,unitcov=hab,survcov=obs)

is.pao(cefl)

names(cefl)
class(cefl)

cefl$unitcov
cefl$survcov

mod1_cefl<-occMod(model=list(psi~1,p~1),data=cefl,type="so")
mod2_cefl<-occMod(model=list(psi~Lat,p~1),data=cefl,type="so")
mod3_cefl<-occMod(model=list(psi~Long,p~1),data=cefl,type="so")
mod4_cefl<-occMod(model=list(psi~Lat+Long,p~1),data=cefl,type="so")
mod5_cefl<-occMod(model=list(psi~Hab,p~1),data=cefl,type="so")
mod6_cefl<-occMod(model=list(psi~Hab+Depth,p~1),data=cefl,type="so")
mod7_cefl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cefl,type="so")
mod8_cefl<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cefl,type="so")
mod9_cefl<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cefl,type="so")
mod10_cefl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cefl,type="so")
mod11_cefl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cefl,type="so")
mod12_cefl<-occMod(model=list(psi~1,p~Effort),data=cefl,type="so")
mod13_cefl<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cefl,type="so")
mod14_cefl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cefl,type="so")
mod15_cefl<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cefl,type="so")
mod16_cefl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cefl,type="so")
mod17_cefl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cefl,type="so")
mod18_cefl<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cefl,type="so")
mod19_cefl<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cefl,type="so")
mod20_cefl<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cefl,type="so")

cefl_models<-list(mod1_cefl,mod2_cefl,mod3_cefl,mod4_cefl,mod5_cefl,mod6_cefl,mod7_cefl,mod8_cefl,mod9_cefl,mod10_cefl,mod11_cefl,mod12_cefl,mod13_cefl,mod14_cefl,mod15_cefl,mod16_cefl,mod17_cefl,mod18_cefl,mod19_cefl,mod20_cefl)
cefl_results<-createAicTable(cefl_models)
summary(cefl_results)
capture.output(cefl_results,file="nwhi_cefl.txt")

write.table((cefl_results[["table"]]),file = "nwhi_cefl_AICTable.csv",sep = ",")

cefl.psi.ma<-modAvg(aic.tab=cefl_results,param="psi",index = 1:nrow(cefl_results$table),conf = 0.95,predict = F,global_nwhi)
cefl.p.ma<-modAvg(aic.tab=cefl_results,param="p",index = 1:nrow(cefl_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cefl.psi.ma,file="nwhi_cefl_psi.csv",sep=",")
write.table(cefl.p.ma,file="nwhi_cefl_p.csv",sep=",")

##########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CEIN")
getwd()

cein_count<-read.csv("CEIN_count.csv")

cein_count<-data.frame(cein_count,row.names = 1)

cein<-createPao(data=cein_count,unitcov=hab,survcov=obs)

is.pao(cein)

names(cein)
class(cein)

cein$unitcov
cein$survcov

mod1_cein<-occMod(model=list(psi~1,p~1),data=cein,type="so")
mod2_cein<-occMod(model=list(psi~Lat,p~1),data=cein,type="so")
mod3_cein<-occMod(model=list(psi~Long,p~1),data=cein,type="so")
mod4_cein<-occMod(model=list(psi~Lat+Long,p~1),data=cein,type="so")
mod5_cein<-occMod(model=list(psi~Hab,p~1),data=cein,type="so")
mod6_cein<-occMod(model=list(psi~Hab+Depth,p~1),data=cein,type="so")
mod7_cein<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cein,type="so")
mod8_cein<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cein,type="so")
mod9_cein<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cein,type="so")
mod10_cein<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cein,type="so")
mod11_cein<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cein,type="so")
mod12_cein<-occMod(model=list(psi~1,p~Effort),data=cein,type="so")
mod13_cein<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cein,type="so")
mod14_cein<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cein,type="so")
mod15_cein<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cein,type="so")
mod16_cein<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cein,type="so")
mod17_cein<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cein,type="so")
mod18_cein<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cein,type="so")
mod19_cein<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cein,type="so")
mod20_cein<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cein,type="so")

cein_models<-list(mod1_cein,mod2_cein,mod3_cein,mod4_cein,mod5_cein,mod6_cein,mod7_cein,mod8_cein,mod9_cein,mod10_cein,mod11_cein,mod12_cein,mod13_cein,mod14_cein,mod15_cein,mod16_cein,mod17_cein,mod18_cein,mod19_cein,mod20_cein)
cein_results<-createAicTable(cein_models)
summary(cein_results)
capture.output(cein_results,file="nwhi_cein.txt")

write.table((cein_results[["table"]]),file = "nwhi_cein_AICTable.csv",sep = ",")

cein.psi.ma<-modAvg(aic.tab=cein_results,param="psi",index = 1:nrow(cein_results$table),conf = 0.95,predict = F,global_nwhi)
cein.p.ma<-modAvg(aic.tab=cein_results,param="p",index = 1:nrow(cein_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cein.psi.ma,file="nwhi_cein_psi.csv",sep=",")
write.table(cein.p.ma,file="nwhi_cein_p.csv",sep=",")

##########################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CELO")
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
capture.output(celo_results,file="nwhi_celo.txt")

write.table((celo_results[["table"]]),file = "nwhi_celo_AICTable.csv",sep = ",")

celo.psi.ma<-modAvg(aic.tab=celo_results,param="psi",index = 1:nrow(celo_results$table),conf = 0.95,predict = F,global_nwhi)
celo.p.ma<-modAvg(aic.tab=celo_results,param="p",index = 1:nrow(celo_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(celo.psi.ma,file="nwhi_celo_psi.csv",sep=",")
write.table(celo.p.ma,file="nwhi_celo_p.csv",sep=",")

###############################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CEPO")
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
capture.output(cepo_results,file="nwhi_cepo.txt")

write.table((cepo_results[["table"]]),file = "nwhi_cepo_AICTable.csv",sep = ",")

cepo.psi.ma<-modAvg(aic.tab=cepo_results,param="psi",index = 1:nrow(cepo_results$table),conf = 0.95,predict = F,global_nwhi)
cepo.p.ma<-modAvg(aic.tab=cepo_results,param="p",index = 1:nrow(cepo_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cepo.psi.ma,file="nwhi_cepo_psi.csv",sep=",")
write.table(cepo.p.ma,file="nwhi_cepo_p.csv",sep=",")

##########################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHAC")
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
capture.output(chac_results,file="nwhi_chac.txt")

write.table((chac_results[["table"]]),file = "nwhi_chac_AICTable.csv",sep = ",")

chac.psi.ma<-modAvg(aic.tab=chac_results,param="psi",index = 1:nrow(chac_results$table),conf = 0.95,predict = F,global_nwhi)
chac.p.ma<-modAvg(aic.tab=chac_results,param="p",index = 1:nrow(chac_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chac.psi.ma,file="nwhi_chac_psi.csv",sep=",")
write.table(chac.p.ma,file="nwhi_chac_p.csv",sep=",")

#################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHAG")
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
capture.output(chag_results,file="nwhi_chag.txt")

write.table((chag_results[["table"]]),file = "nwhi_chag_AICTable.csv",sep = ",")

chag.psi.ma<-modAvg(aic.tab=chag_results,param="psi",index = 1:nrow(chag_results$table),conf = 0.95,predict = F,global_nwhi)
chag.p.ma<-modAvg(aic.tab=chag_results,param="p",index = 1:nrow(chag_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chag.psi.ma,file="nwhi_chag_psi.csv",sep=",")
write.table(chag.p.ma,file="nwhi_chag_p.csv",sep=",")

###########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHAU")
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
capture.output(chau_results,file="nwhi_chau.txt")

write.table((chau_results[["table"]]),file = "nwhi_chau_AICTable.csv",sep = ",")

chau.psi.ma<-modAvg(aic.tab=chau_results,param="psi",index = 1:nrow(chau_results$table),conf = 0.95,predict = F,global_nwhi)
chau.p.ma<-modAvg(aic.tab=chau_results,param="p",index = 1:nrow(chau_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chau.psi.ma,file="nwhi_chau_psi.csv",sep=",")
write.table(chau.p.ma,file="nwhi_chau_p.csv",sep=",")

##################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHCI")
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
capture.output(chci_results,file="nwhi_chci.txt")

write.table((chci_results[["table"]]),file = "nwhi_chci_AICTable.csv",sep = ",")

chci.psi.ma<-modAvg(aic.tab=chci_results,param="psi",index = 1:nrow(chci_results$table),conf = 0.95,predict = F,global_nwhi)
chci.p.ma<-modAvg(aic.tab=chci_results,param="p",index = 1:nrow(chci_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chci.psi.ma,file="nwhi_chci_psi.csv",sep=",")
write.table(chci.p.ma,file="nwhi_chci_p.csv",sep=",")

####################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHFR")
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
capture.output(chfr_results,file="nwhi_chfr.txt")

write.table((chfr_results[["table"]]),file = "nwhi_chfr_AICTable.csv",sep = ",")

chfr.psi.ma<-modAvg(aic.tab=chfr_results,param="psi",index = 1:nrow(chfr_results$table),conf = 0.95,predict = F,global_nwhi)
chfr.p.ma<-modAvg(aic.tab=chfr_results,param="p",index = 1:nrow(chfr_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chfr.psi.ma,file="nwhi_chfr_psi.csv",sep=",")
write.table(chfr.p.ma,file="nwhi_chfr_p.csv",sep=",")

#############################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHHA")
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
capture.output(chha_results,file="nwhi_chha.txt")

write.table((chha_results[["table"]]),file = "nwhi_chha_AICTable.csv",sep = ",")

chha.psi.ma<-modAvg(aic.tab=chha_results,param="psi",index = 1:nrow(chha_results$table),conf = 0.95,predict = F,global_nwhi)
chha.p.ma<-modAvg(aic.tab=chha_results,param="p",index = 1:nrow(chha_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chha.psi.ma,file="nwhi_chha_psi.csv",sep=",")
write.table(chha.p.ma,file="nwhi_chha_p.csv",sep=",")

###########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHIN")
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
capture.output(chin_results,file="nwhi_chin.txt")

write.table((chin_results[["table"]]),file = "nwhi_chin_AICTable.csv",sep = ",")

chin.psi.ma<-modAvg(aic.tab=chin_results,param="psi",index = 1:nrow(chin_results$table),conf = 0.95,predict = F,global_nwhi)
chin.p.ma<-modAvg(aic.tab=chin_results,param="p",index = 1:nrow(chin_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chin.psi.ma,file="nwhi_chin_psi.csv",sep=",")
write.table(chin.p.ma,file="nwhi_chin_p.csv",sep=",")

#########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHKL")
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
capture.output(chkl_results,file="nwhi_chkl.txt")

write.table((chkl_results[["table"]]),file = "nwhi_chkl_AICTable.csv",sep = ",")

chkl.psi.ma<-modAvg(aic.tab=chkl_results,param="psi",index = 1:nrow(chkl_results$table),conf = 0.95,predict = F,global_nwhi)
chkl.p.ma<-modAvg(aic.tab=chkl_results,param="p",index = 1:nrow(chkl_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chkl.psi.ma,file="nwhi_chkl_psi.csv",sep=",")
write.table(chkl.p.ma,file="nwhi_chkl_p.csv",sep=",")

####################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHLC")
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
capture.output(chlc_results,file="nwhi_chlc.txt")

write.table((chlc_results[["table"]]),file = "nwhi_chlc_AICTable.csv",sep = ",")

chlc.psi.ma<-modAvg(aic.tab=chlc_results,param="psi",index = 1:nrow(chlc_results$table),conf = 0.95,predict = F,global_nwhi)
chlc.p.ma<-modAvg(aic.tab=chlc_results,param="p",index = 1:nrow(chlc_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chlc.psi.ma,file="nwhi_chlc_psi.csv",sep=",")
write.table(chlc.p.ma,file="nwhi_chlc_p.csv",sep=",")

###############################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHLT")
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
capture.output(chlt_results,file="nwhi_chlt.txt")

write.table((chlt_results[["table"]]),file = "nwhi_chlt_AICTable.csv",sep = ",")

chlt.psi.ma<-modAvg(aic.tab=chlt_results,param="psi",index = 1:nrow(chlt_results$table),conf = 0.95,predict = F,global_nwhi)
chlt.p.ma<-modAvg(aic.tab=chlt_results,param="p",index = 1:nrow(chlt_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chlt.psi.ma,file="nwhi_chlt_psi.csv",sep=",")
write.table(chlt.p.ma,file="nwhi_chlt_p.csv",sep=",")

#######################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHLU")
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
capture.output(chlu_results,file="nwhi_chlu.txt")

write.table((chlu_results[["table"]]),file = "nwhi_chlu_AICTable.csv",sep = ",")

chlu.psi.ma<-modAvg(aic.tab=chlu_results,param="psi",index = 1:nrow(chlu_results$table),conf = 0.95,predict = F,global_nwhi)
chlu.p.ma<-modAvg(aic.tab=chlu_results,param="p",index = 1:nrow(chlu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chlu.psi.ma,file="nwhi_chlu_psi.csv",sep=",")
write.table(chlu.p.ma,file="nwhi_chlu_p.csv",sep=",")

######################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHMI")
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
capture.output(chmi_results,file="nwhi_chmi.txt")

write.table((chmi_results[["table"]]),file = "nwhi_chmi_AICTable.csv",sep = ",")

chmi.psi.ma<-modAvg(aic.tab=chmi_results,param="psi",index = 1:nrow(chmi_results$table),conf = 0.95,predict = F,global_nwhi)
chmi.p.ma<-modAvg(aic.tab=chmi_results,param="p",index = 1:nrow(chmi_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chmi.psi.ma,file="nwhi_chmi_psi.csv",sep=",")
write.table(chmi.p.ma,file="nwhi_chmi_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHMU")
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
capture.output(chmu_results,file="nwhi_chmu.txt")

write.table((chmu_results[["table"]]),file = "nwhi_chmu_AICTable.csv",sep = ",")

chmu.psi.ma<-modAvg(aic.tab=chmu_results,param="psi",index = 1:nrow(chmu_results$table),conf = 0.95,predict = F,global_nwhi)
chmu.p.ma<-modAvg(aic.tab=chmu_results,param="p",index = 1:nrow(chmu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chmu.psi.ma,file="nwhi_chmu_psi.csv",sep=",")
write.table(chmu.p.ma,file="nwhi_chmu_p.csv",sep=",")

########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHOR")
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
capture.output(chor_results,file="nwhi_chor.txt")

write.table((chor_results[["table"]]),file = "nwhi_chor_AICTable.csv",sep = ",")

chor.psi.ma<-modAvg(aic.tab=chor_results,param="psi",index = 1:nrow(chor_results$table),conf = 0.95,predict = F,global_nwhi)
chor.p.ma<-modAvg(aic.tab=chor_results,param="p",index = 1:nrow(chor_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chor.psi.ma,file="nwhi_chor_psi.csv",sep=",")
write.table(chor.p.ma,file="nwhi_chor_p.csv",sep=",")

###################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHOV")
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
capture.output(chov_results,file="nwhi_chov.txt")

write.table((chov_results[["table"]]),file = "nwhi_chov_AICTable.csv",sep = ",")

chov.psi.ma<-modAvg(aic.tab=chov_results,param="psi",index = 1:nrow(chov_results$table),conf = 0.95,predict = F,global_nwhi)
chov.p.ma<-modAvg(aic.tab=chov_results,param="p",index = 1:nrow(chov_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chov.psi.ma,file="nwhi_chov_psi.csv",sep=",")
write.table(chov.p.ma,file="nwhi_chov_p.csv",sep=",")

############################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHPE")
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
capture.output(chpe_results,file="nwhi_chpe.txt")

write.table((chpe_results[["table"]]),file = "nwhi_chpe_AICTable.csv",sep = ",")

chpe.psi.ma<-modAvg(aic.tab=chpe_results,param="psi",index = 1:nrow(chpe_results$table),conf = 0.95,predict = F,global_nwhi)
chpe.p.ma<-modAvg(aic.tab=chpe_results,param="p",index = 1:nrow(chpe_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chpe.psi.ma,file="nwhi_chpe_psi.csv",sep=",")
write.table(chpe.p.ma,file="nwhi_chpe_p.csv",sep=",")

########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHQU")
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
capture.output(chqu_results,file="nwhi_chqu.txt")

write.table((chqu_results[["table"]]),file = "nwhi_chqu_AICTable.csv",sep = ",")

chqu.psi.ma<-modAvg(aic.tab=chqu_results,param="psi",index = 1:nrow(chqu_results$table),conf = 0.95,predict = F,global_nwhi)
chqu.p.ma<-modAvg(aic.tab=chqu_results,param="p",index = 1:nrow(chqu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chqu.psi.ma,file="nwhi_chqu_psi.csv",sep=",")
write.table(chqu.p.ma,file="nwhi_chqu_p.csv",sep=",")

###################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHSO")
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
capture.output(chso_results,file="nwhi_chso.txt")

write.table((chso_results[["table"]]),file = "nwhi_chso_AICTable.csv",sep = ",")

chso.psi.ma<-modAvg(aic.tab=chso_results,param="psi",index = 1:nrow(chso_results$table),conf = 0.95,predict = F,global_nwhi)
chso.p.ma<-modAvg(aic.tab=chso_results,param="p",index = 1:nrow(chso_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chso.psi.ma,file="nwhi_chso_psi.csv",sep=",")
write.table(chso.p.ma,file="nwhi_chso_p.csv",sep=",")

########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHTR")
getwd()

chtr_count<-read.csv("CHTR_count.csv")

chtr_count<-data.frame(chtr_count,row.names = 1)

chtr<-createPao(data=chtr_count,unitcov=hab,survcov=obs)

is.pao(chtr)

names(chtr)
class(chtr)

chtr$unitcov
chtr$survcov

mod1_chtr<-occMod(model=list(psi~1,p~1),data=chtr,type="so")
mod2_chtr<-occMod(model=list(psi~Lat,p~1),data=chtr,type="so")
mod3_chtr<-occMod(model=list(psi~Long,p~1),data=chtr,type="so")
mod4_chtr<-occMod(model=list(psi~Lat+Long,p~1),data=chtr,type="so")
mod5_chtr<-occMod(model=list(psi~Hab,p~1),data=chtr,type="so")
mod6_chtr<-occMod(model=list(psi~Hab+Depth,p~1),data=chtr,type="so")
mod7_chtr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=chtr,type="so")
mod8_chtr<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=chtr,type="so")
mod9_chtr<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=chtr,type="so")
mod10_chtr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chtr,type="so")
mod11_chtr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chtr,type="so")
mod12_chtr<-occMod(model=list(psi~1,p~Effort),data=chtr,type="so")
mod13_chtr<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chtr,type="so")
mod14_chtr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=chtr,type="so")
mod15_chtr<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=chtr,type="so")
mod16_chtr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=chtr,type="so")
mod17_chtr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=chtr,type="so")
mod18_chtr<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=chtr,type="so")
mod19_chtr<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=chtr,type="so")
mod20_chtr<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=chtr,type="so")

chtr_models<-list(mod1_chtr,mod2_chtr,mod3_chtr,mod4_chtr,mod5_chtr,mod6_chtr,mod7_chtr,mod8_chtr,mod9_chtr,mod10_chtr,mod11_chtr,mod12_chtr,mod13_chtr,mod14_chtr,mod15_chtr,mod16_chtr,mod17_chtr,mod18_chtr,mod19_chtr,mod20_chtr)
chtr_results<-createAicTable(chtr_models)
summary(chtr_results)
capture.output(chtr_results,file="nwhi_chtr.txt")

write.table((chtr_results[["table"]]),file = "nwhi_chtr_AICTable.csv",sep = ",")

chtr.psi.ma<-modAvg(aic.tab=chtr_results,param="psi",index = 1:nrow(chtr_results$table),conf = 0.95,predict = F,global_nwhi)
chtr.p.ma<-modAvg(aic.tab=chtr_results,param="p",index = 1:nrow(chtr_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chtr.psi.ma,file="nwhi_chtr_psi.csv",sep=",")
write.table(chtr.p.ma,file="nwhi_chtr_p.csv",sep=",")

#######################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHUB")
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
capture.output(chub_results,file="nwhi_chub.txt")

write.table((chub_results[["table"]]),file = "nwhi_chub_AICTable.csv",sep = ",")

chub.psi.ma<-modAvg(aic.tab=chub_results,param="psi",index = 1:nrow(chub_results$table),conf = 0.95,predict = F,global_nwhi)
chub.p.ma<-modAvg(aic.tab=chub_results,param="p",index = 1:nrow(chub_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chub.psi.ma,file="nwhi_chub_psi.csv",sep=",")
write.table(chub.p.ma,file="nwhi_chub_p.csv",sep=",")

#####################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHUN")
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
capture.output(chun_results,file="nwhi_chun.txt")

write.table((chun_results[["table"]]),file = "nwhi_chun_AICTable.csv",sep = ",")

chun.psi.ma<-modAvg(aic.tab=chun_results,param="psi",index = 1:nrow(chun_results$table),conf = 0.95,predict = F,global_nwhi)
chun.p.ma<-modAvg(aic.tab=chun_results,param="p",index = 1:nrow(chun_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chun.psi.ma,file="nwhi_chun_psi.csv",sep=",")
write.table(chun.p.ma,file="nwhi_chun_p.csv",sep=",")


##################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHVA")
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
capture.output(chva_results,file="nwhi_chva.txt")

write.table((chva_results[["table"]]),file = "nwhi_chva_AICTable.csv",sep = ",")

chva.psi.ma<-modAvg(aic.tab=chva_results,param="psi",index = 1:nrow(chva_results$table),conf = 0.95,predict = F,global_nwhi)
chva.p.ma<-modAvg(aic.tab=chva_results,param="p",index = 1:nrow(chva_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chva.psi.ma,file="nwhi_chva_psi.csv",sep=",")
write.table(chva.p.ma,file="nwhi_chva_p.csv",sep=",")

##############################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CHVE")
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
capture.output(chve_results,file="nwhi_chve.txt")

write.table((chve_results[["table"]]),file = "nwhi_chve_AICTable.csv",sep = ",")

chve.psi.ma<-modAvg(aic.tab=chve_results,param="psi",index = 1:nrow(chve_results$table),conf = 0.95,predict = F,global_nwhi)
chve.p.ma<-modAvg(aic.tab=chve_results,param="p",index = 1:nrow(chve_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(chve.psi.ma,file="nwhi_chve_psi.csv",sep=",")
write.table(chve.p.ma,file="nwhi_chve_p.csv",sep=",")

###############################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CIFA")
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
capture.output(cifa_results,file="nwhi_cifa.txt")

write.table((cifa_results[["table"]]),file = "nwhi_cifa_AICTable.csv",sep = ",")

cifa.psi.ma<-modAvg(aic.tab=cifa_results,param="psi",index = 1:nrow(cifa_results$table),conf = 0.95,predict = F,global_nwhi)
cifa.p.ma<-modAvg(aic.tab=cifa_results,param="p",index = 1:nrow(cifa_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cifa.psi.ma,file="nwhi_cifa_psi.csv",sep=",")
write.table(cifa.p.ma,file="nwhi_cifa_p.csv",sep=",")

###########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CIJO")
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
capture.output(cijo_results,file="nwhi_cijo.txt")

write.table((cijo_results[["table"]]),file = "nwhi_cijo_AICTable.csv",sep = ",")

cijo.psi.ma<-modAvg(aic.tab=cijo_results,param="psi",index = 1:nrow(cijo_results$table),conf = 0.95,predict = F,global_nwhi)
cijo.p.ma<-modAvg(aic.tab=cijo_results,param="p",index = 1:nrow(cijo_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cijo.psi.ma,file="nwhi_cijo_psi.csv",sep=",")
write.table(cijo.p.ma,file="nwhi_cijo_p.csv",sep=",")

###########################################################################################################################################################################################################################################

###########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CIOB")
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
capture.output(ciob_results,file="nwhi_ciob.txt")

write.table((ciob_results[["table"]]),file = "nwhi_ciob_AICTable.csv",sep = ",")

ciob.psi.ma<-modAvg(aic.tab=ciob_results,param="psi",index = 1:nrow(ciob_results$table),conf = 0.95,predict = F,global_nwhi)
ciob.p.ma<-modAvg(aic.tab=ciob_results,param="p",index = 1:nrow(ciob_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ciob.psi.ma,file="nwhi_ciob_psi.csv",sep=",")
write.table(ciob.p.ma,file="nwhi_ciob_p.csv",sep=",")

######################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CIPI")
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
capture.output(cipi_results,file="nwhi_cipi.txt")

write.table((cipi_results[["table"]]),file = "nwhi_cipi_AICTable.csv",sep = ",")

cipi.psi.ma<-modAvg(aic.tab=cipi_results,param="psi",index = 1:nrow(cipi_results$table),conf = 0.95,predict = F,global_nwhi)
cipi.p.ma<-modAvg(aic.tab=cipi_results,param="p",index = 1:nrow(cipi_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cipi.psi.ma,file="nwhi_cipi_psi.csv",sep=",")
write.table(cipi.p.ma,file="nwhi_cipi_p.csv",sep=",")

#######################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CISP")
getwd()

cisp_count<-read.csv("CISP_count.csv")

cisp_count<-data.frame(cisp_count,row.names = 1)

cisp<-createPao(data=cisp_count,unitcov=hab,survcov=obs)

is.pao(cisp)

names(cisp)
class(cisp)

cisp$unitcov
cisp$survcov

mod1_cisp<-occMod(model=list(psi~1,p~1),data=cisp,type="so")
mod2_cisp<-occMod(model=list(psi~Lat,p~1),data=cisp,type="so")
mod3_cisp<-occMod(model=list(psi~Long,p~1),data=cisp,type="so")
mod4_cisp<-occMod(model=list(psi~Lat+Long,p~1),data=cisp,type="so")
mod5_cisp<-occMod(model=list(psi~Hab,p~1),data=cisp,type="so")
mod6_cisp<-occMod(model=list(psi~Hab+Depth,p~1),data=cisp,type="so")
mod7_cisp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=cisp,type="so")
mod8_cisp<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=cisp,type="so")
mod9_cisp<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=cisp,type="so")
mod10_cisp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cisp,type="so")
mod11_cisp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cisp,type="so")
mod12_cisp<-occMod(model=list(psi~1,p~Effort),data=cisp,type="so")
mod13_cisp<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cisp,type="so")
mod14_cisp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=cisp,type="so")
mod15_cisp<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=cisp,type="so")
mod16_cisp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=cisp,type="so")
mod17_cisp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=cisp,type="so")
mod18_cisp<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=cisp,type="so")
mod19_cisp<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=cisp,type="so")
mod20_cisp<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=cisp,type="so")

cisp_models<-list(mod1_cisp,mod2_cisp,mod3_cisp,mod4_cisp,mod5_cisp,mod6_cisp,mod7_cisp,mod8_cisp,mod9_cisp,mod10_cisp,mod11_cisp,mod12_cisp,mod13_cisp,mod14_cisp,mod15_cisp,mod16_cisp,mod17_cisp,mod18_cisp,mod19_cisp,mod20_cisp)
cisp_results<-createAicTable(cisp_models)
summary(cisp_results)
capture.output(cisp_results,file="nwhi_cisp.txt")

write.table((cisp_results[["table"]]),file = "nwhi_cisp_AICTable.csv",sep = ",")

cisp.psi.ma<-modAvg(aic.tab=cisp_results,param="psi",index = 1:nrow(cisp_results$table),conf = 0.95,predict = F,global_nwhi)
cisp.p.ma<-modAvg(aic.tab=cisp_results,param="p",index = 1:nrow(cisp_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(cisp.psi.ma,file="nwhi_cisp_psi.csv",sep=",")
write.table(cisp.p.ma,file="nwhi_cisp_p.csv",sep=",")

################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CIVA")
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
capture.output(civa_results,file="nwhi_civa.txt")

write.table((civa_results[["table"]]),file = "nwhi_civa_AICTable.csv",sep = ",")

civa.psi.ma<-modAvg(aic.tab=civa_results,param="psi",index = 1:nrow(civa_results$table),conf = 0.95,predict = F,global_nwhi)
civa.p.ma<-modAvg(aic.tab=civa_results,param="p",index = 1:nrow(civa_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(civa.psi.ma,file="nwhi_civa_psi.csv",sep=",")
write.table(civa.p.ma,file="nwhi_civa_p.csv",sep=",")

####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/COBA")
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
capture.output(coba_results,file="nwhi_coba.txt")

write.table((coba_results[["table"]]),file = "nwhi_coba_AICTable.csv",sep = ",")

coba.psi.ma<-modAvg(aic.tab=coba_results,param="psi",index = 1:nrow(coba_results$table),conf = 0.95,predict = F,global_nwhi)
coba.p.ma<-modAvg(aic.tab=coba_results,param="p",index = 1:nrow(coba_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(coba.psi.ma,file="nwhi_coba_psi.csv",sep=",")
write.table(coba.p.ma,file="nwhi_coba_p.csv",sep=",")

##############################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/COFL")
getwd()

COFL_count<-read.csv("COFL_count.csv")

COFL_count<-data.frame(COFL_count,row.names = 1)

COFL<-createPao(data=COFL_count,unitcov=hab,survcov=obs)

is.pao(COFL)

names(COFL)
class(COFL)

COFL$unitcov
COFL$survcov

mod1_COFL<-occMod(model=list(psi~1,p~1),data=COFL,type="so")
mod2_COFL<-occMod(model=list(psi~Lat,p~1),data=COFL,type="so")
mod3_COFL<-occMod(model=list(psi~Long,p~1),data=COFL,type="so")
mod4_COFL<-occMod(model=list(psi~Lat+Long,p~1),data=COFL,type="so")
mod5_COFL<-occMod(model=list(psi~Hab,p~1),data=COFL,type="so")
mod6_COFL<-occMod(model=list(psi~Hab+Depth,p~1),data=COFL,type="so")
mod7_COFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=COFL,type="so")
mod8_COFL<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=COFL,type="so")
mod9_COFL<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=COFL,type="so")
mod10_COFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=COFL,type="so")
mod11_COFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=COFL,type="so")
mod12_COFL<-occMod(model=list(psi~1,p~Effort),data=COFL,type="so")
mod13_COFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=COFL,type="so")
mod14_COFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=COFL,type="so")
mod15_COFL<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=COFL,type="so")
mod16_COFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=COFL,type="so")
mod17_COFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=COFL,type="so")
mod18_COFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=COFL,type="so")
mod19_COFL<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=COFL,type="so")
mod20_COFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=COFL,type="so")

COFL_models<-list(mod1_COFL,mod2_COFL,mod3_COFL,mod4_COFL,mod5_COFL,mod6_COFL,mod7_COFL,mod8_COFL,mod9_COFL,mod10_COFL,mod11_COFL,mod12_COFL,mod13_COFL,mod14_COFL,mod15_COFL,mod16_COFL,mod17_COFL,mod18_COFL,mod19_COFL,mod20_COFL)
COFL_results<-createAicTable(COFL_models)
summary(COFL_results)
capture.output(COFL_results,file="nwhi_COFL.txt")

write.table((COFL_results[["table"]]),file = "nwhi_COFL_AICTable.csv",sep = ",")

COFL.psi.ma<-modAvg(aic.tab=COFL_results,param="psi",index = 1:nrow(COFL_results$table),conf = 0.95,predict = F,global_nwhi)
COFL.p.ma<-modAvg(aic.tab=COFL_results,param="p",index = 1:nrow(COFL_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(COFL.psi.ma,file="nwhi_COFL_psi.csv",sep=",")
write.table(COFL.p.ma,file="nwhi_COFL_p.csv",sep=",")

################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/COGA")
getwd()

COGA_count<-read.csv("COGA_count.csv")

COGA_count<-data.frame(COGA_count,row.names = 1)

COGA<-createPao(data=COGA_count,unitcov=hab,survcov=obs)

is.pao(COGA)

names(COGA)
class(COGA)

COGA$unitcov
COGA$survcov

mod1_COGA<-occMod(model=list(psi~1,p~1),data=COGA,type="so")
mod2_COGA<-occMod(model=list(psi~Lat,p~1),data=COGA,type="so")
mod3_COGA<-occMod(model=list(psi~Long,p~1),data=COGA,type="so")
mod4_COGA<-occMod(model=list(psi~Lat+Long,p~1),data=COGA,type="so")
mod5_COGA<-occMod(model=list(psi~Hab,p~1),data=COGA,type="so")
mod6_COGA<-occMod(model=list(psi~Hab+Depth,p~1),data=COGA,type="so")
mod7_COGA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=COGA,type="so")
mod8_COGA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=COGA,type="so")
mod9_COGA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=COGA,type="so")
mod10_COGA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=COGA,type="so")
mod11_COGA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=COGA,type="so")
mod12_COGA<-occMod(model=list(psi~1,p~Effort),data=COGA,type="so")
mod13_COGA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=COGA,type="so")
mod14_COGA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=COGA,type="so")
mod15_COGA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=COGA,type="so")
mod16_COGA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=COGA,type="so")
mod17_COGA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=COGA,type="so")
mod18_COGA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=COGA,type="so")
mod19_COGA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=COGA,type="so")
mod20_COGA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=COGA,type="so")

COGA_models<-list(mod1_COGA,mod2_COGA,mod3_COGA,mod4_COGA,mod5_COGA,mod6_COGA,mod7_COGA,mod8_COGA,mod9_COGA,mod10_COGA,mod11_COGA,mod12_COGA,mod13_COGA,mod14_COGA,mod15_COGA,mod16_COGA,mod17_COGA,mod18_COGA,mod19_COGA,mod20_COGA)
COGA_results<-createAicTable(COGA_models)
summary(COGA_results)
capture.output(COGA_results,file="nwhi_COGA.txt")

write.table((COGA_results[["table"]]),file = "nwhi_COGA_AICTable.csv",sep = ",")

COGA.psi.ma<-modAvg(aic.tab=COGA_results,param="psi",index = 1:nrow(COGA_results$table),conf = 0.95,predict = F,global_nwhi)
COGA.p.ma<-modAvg(aic.tab=COGA_results,param="p",index = 1:nrow(COGA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(COGA.psi.ma,file="nwhi_COGA_psi.csv",sep=",")
write.table(COGA.p.ma,file="nwhi_COGA_p.csv",sep=",")

#########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/COVE")
getwd()

COVE_count<-read.csv("COVE_count.csv")

COVE_count<-data.frame(COVE_count,row.names = 1)

COVE<-createPao(data=COVE_count,unitcov=hab,survcov=obs)

is.pao(COVE)

names(COVE)
class(COVE)

COVE$unitcov
COVE$survcov

mod1_COVE<-occMod(model=list(psi~1,p~1),data=COVE,type="so")
mod2_COVE<-occMod(model=list(psi~Lat,p~1),data=COVE,type="so")
mod3_COVE<-occMod(model=list(psi~Long,p~1),data=COVE,type="so")
mod4_COVE<-occMod(model=list(psi~Lat+Long,p~1),data=COVE,type="so")
mod5_COVE<-occMod(model=list(psi~Hab,p~1),data=COVE,type="so")
mod6_COVE<-occMod(model=list(psi~Hab+Depth,p~1),data=COVE,type="so")
mod7_COVE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=COVE,type="so")
mod8_COVE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=COVE,type="so")
mod9_COVE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=COVE,type="so")
mod10_COVE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=COVE,type="so")
mod11_COVE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=COVE,type="so")
mod12_COVE<-occMod(model=list(psi~1,p~Effort),data=COVE,type="so")
mod13_COVE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=COVE,type="so")
mod14_COVE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=COVE,type="so")
mod15_COVE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=COVE,type="so")
mod16_COVE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=COVE,type="so")
mod17_COVE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=COVE,type="so")
mod18_COVE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=COVE,type="so")
mod19_COVE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=COVE,type="so")
mod20_COVE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=COVE,type="so")

COVE_models<-list(mod1_COVE,mod2_COVE,mod3_COVE,mod4_COVE,mod5_COVE,mod6_COVE,mod7_COVE,mod8_COVE,mod9_COVE,mod10_COVE,mod11_COVE,mod12_COVE,mod13_COVE,mod14_COVE,mod15_COVE,mod16_COVE,mod17_COVE,mod18_COVE,mod19_COVE,mod20_COVE)
COVE_results<-createAicTable(COVE_models)
summary(COVE_results)
capture.output(COVE_results,file="nwhi_COVE.txt")

write.table((COVE_results[["table"]]),file = "nwhi_COVE_AICTable.csv",sep = ",")

COVE.psi.ma<-modAvg(aic.tab=COVE_results,param="psi",index = 1:nrow(COVE_results$table),conf = 0.95,predict = F,global_nwhi)
COVE.p.ma<-modAvg(aic.tab=COVE_results,param="p",index = 1:nrow(COVE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(COVE.psi.ma,file="nwhi_COVE_psi.csv",sep=",")
write.table(COVE.p.ma,file="nwhi_COVE_p.csv",sep=",")

###################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CTHA")
getwd()

CTHA_count<-read.csv("CTHA_count.csv")

CTHA_count<-data.frame(CTHA_count,row.names = 1)

CTHA<-createPao(data=CTHA_count,unitcov=hab,survcov=obs)

is.pao(CTHA)

names(CTHA)
class(CTHA)

CTHA$unitcov
CTHA$survcov

mod1_CTHA<-occMod(model=list(psi~1,p~1),data=CTHA,type="so")
mod2_CTHA<-occMod(model=list(psi~Lat,p~1),data=CTHA,type="so")
mod3_CTHA<-occMod(model=list(psi~Long,p~1),data=CTHA,type="so")
mod4_CTHA<-occMod(model=list(psi~Lat+Long,p~1),data=CTHA,type="so")
mod5_CTHA<-occMod(model=list(psi~Hab,p~1),data=CTHA,type="so")
mod6_CTHA<-occMod(model=list(psi~Hab+Depth,p~1),data=CTHA,type="so")
mod7_CTHA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=CTHA,type="so")
mod8_CTHA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=CTHA,type="so")
mod9_CTHA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=CTHA,type="so")
mod10_CTHA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=CTHA,type="so")
mod11_CTHA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=CTHA,type="so")
mod12_CTHA<-occMod(model=list(psi~1,p~Effort),data=CTHA,type="so")
mod13_CTHA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=CTHA,type="so")
mod14_CTHA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=CTHA,type="so")
mod15_CTHA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=CTHA,type="so")
mod16_CTHA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=CTHA,type="so")
mod17_CTHA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=CTHA,type="so")
mod18_CTHA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=CTHA,type="so")
mod19_CTHA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=CTHA,type="so")
mod20_CTHA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=CTHA,type="so")

CTHA_models<-list(mod1_CTHA,mod2_CTHA,mod3_CTHA,mod4_CTHA,mod5_CTHA,mod6_CTHA,mod7_CTHA,mod8_CTHA,mod9_CTHA,mod10_CTHA,mod11_CTHA,mod12_CTHA,mod13_CTHA,mod14_CTHA,mod15_CTHA,mod16_CTHA,mod17_CTHA,mod18_CTHA,mod19_CTHA,mod20_CTHA)
CTHA_results<-createAicTable(CTHA_models)
summary(CTHA_results)
capture.output(CTHA_results,file="nwhi_CTHA.txt")

write.table((CTHA_results[["table"]]),file = "nwhi_CTHA_AICTable.csv",sep = ",")

CTHA.psi.ma<-modAvg(aic.tab=CTHA_results,param="psi",index = 1:nrow(CTHA_results$table),conf = 0.95,predict = F,global_nwhi)
CTHA.p.ma<-modAvg(aic.tab=CTHA_results,param="p",index = 1:nrow(CTHA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(CTHA.psi.ma,file="nwhi_CTHA_psi.csv",sep=",")
write.table(CTHA.p.ma,file="nwhi_CTHA_p.csv",sep=",")

###################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/CTST")
getwd()

CTST_count<-read.csv("CTST_count.csv")

CTST_count<-data.frame(CTST_count,row.names = 1)

CTST<-createPao(data=CTST_count,unitcov=hab,survcov=obs)

is.pao(CTST)

names(CTST)
class(CTST)

CTST$unitcov
CTST$survcov

mod1_CTST<-occMod(model=list(psi~1,p~1),data=CTST,type="so")
mod2_CTST<-occMod(model=list(psi~Lat,p~1),data=CTST,type="so")
mod3_CTST<-occMod(model=list(psi~Long,p~1),data=CTST,type="so")
mod4_CTST<-occMod(model=list(psi~Lat+Long,p~1),data=CTST,type="so")
mod5_CTST<-occMod(model=list(psi~Hab,p~1),data=CTST,type="so")
mod6_CTST<-occMod(model=list(psi~Hab+Depth,p~1),data=CTST,type="so")
mod7_CTST<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=CTST,type="so")
mod8_CTST<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=CTST,type="so")
mod9_CTST<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=CTST,type="so")
mod10_CTST<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=CTST,type="so")
mod11_CTST<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=CTST,type="so")
mod12_CTST<-occMod(model=list(psi~1,p~Effort),data=CTST,type="so")
mod13_CTST<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=CTST,type="so")
mod14_CTST<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=CTST,type="so")
mod15_CTST<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=CTST,type="so")
mod16_CTST<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=CTST,type="so")
mod17_CTST<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=CTST,type="so")
mod18_CTST<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=CTST,type="so")
mod19_CTST<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=CTST,type="so")
mod20_CTST<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=CTST,type="so")

CTST_models<-list(mod1_CTST,mod2_CTST,mod3_CTST,mod4_CTST,mod5_CTST,mod6_CTST,mod7_CTST,mod8_CTST,mod9_CTST,mod10_CTST,mod11_CTST,mod12_CTST,mod13_CTST,mod14_CTST,mod15_CTST,mod16_CTST,mod17_CTST,mod18_CTST,mod19_CTST,mod20_CTST)
CTST_results<-createAicTable(CTST_models)
summary(CTST_results)
capture.output(CTST_results,file="nwhi_CTST.txt")

write.table((CTST_results[["table"]]),file = "nwhi_CTST_AICTable.csv",sep = ",")

CTST.psi.ma<-modAvg(aic.tab=CTST_results,param="psi",index = 1:nrow(CTST_results$table),conf = 0.95,predict = F,global_nwhi)
CTST.p.ma<-modAvg(aic.tab=CTST_results,param="p",index = 1:nrow(CTST_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(CTST.psi.ma,file="nwhi_CTST_psi.csv",sep=",")
write.table(CTST.p.ma,file="nwhi_CTST_p.csv",sep=",")

###############################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/DAAL")
getwd()

DAAL_count<-read.csv("DAAL_count.csv")

DAAL_count<-data.frame(DAAL_count,row.names = 1)

DAAL<-createPao(data=DAAL_count,unitcov=hab,survcov=obs)

is.pao(DAAL)

names(DAAL)
class(DAAL)

DAAL$unitcov
DAAL$survcov

mod1_DAAL<-occMod(model=list(psi~1,p~1),data=DAAL,type="so")
mod2_DAAL<-occMod(model=list(psi~Lat,p~1),data=DAAL,type="so")
mod3_DAAL<-occMod(model=list(psi~Long,p~1),data=DAAL,type="so")
mod4_DAAL<-occMod(model=list(psi~Lat+Long,p~1),data=DAAL,type="so")
mod5_DAAL<-occMod(model=list(psi~Hab,p~1),data=DAAL,type="so")
mod6_DAAL<-occMod(model=list(psi~Hab+Depth,p~1),data=DAAL,type="so")
mod7_DAAL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=DAAL,type="so")
mod8_DAAL<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=DAAL,type="so")
mod9_DAAL<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=DAAL,type="so")
mod10_DAAL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DAAL,type="so")
mod11_DAAL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DAAL,type="so")
mod12_DAAL<-occMod(model=list(psi~1,p~Effort),data=DAAL,type="so")
mod13_DAAL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DAAL,type="so")
mod14_DAAL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=DAAL,type="so")
mod15_DAAL<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=DAAL,type="so")
mod16_DAAL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DAAL,type="so")
mod17_DAAL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=DAAL,type="so")
mod18_DAAL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DAAL,type="so")
mod19_DAAL<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DAAL,type="so")
mod20_DAAL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=DAAL,type="so")

DAAL_models<-list(mod1_DAAL,mod2_DAAL,mod3_DAAL,mod4_DAAL,mod5_DAAL,mod6_DAAL,mod7_DAAL,mod8_DAAL,mod9_DAAL,mod10_DAAL,mod11_DAAL,mod12_DAAL,mod13_DAAL,mod14_DAAL,mod15_DAAL,mod16_DAAL,mod17_DAAL,mod18_DAAL,mod19_DAAL,mod20_DAAL)
DAAL_results<-createAicTable(DAAL_models)
summary(DAAL_results)
capture.output(DAAL_results,file="nwhi_DAAL.txt")

write.table((DAAL_results[["table"]]),file = "nwhi_DAAL_AICTable.csv",sep = ",")

DAAL.psi.ma<-modAvg(aic.tab=DAAL_results,param="psi",index = 1:nrow(DAAL_results$table),conf = 0.95,predict = F,global_nwhi)
DAAL.p.ma<-modAvg(aic.tab=DAAL_results,param="p",index = 1:nrow(DAAL_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(DAAL.psi.ma,file="nwhi_DAAL_psi.csv",sep=",")
write.table(DAAL.p.ma,file="nwhi_DAAL_p.csv",sep=",")

#########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/DEBA")
getwd()

DEBA_count<-read.csv("DEBA_count.csv")

DEBA_count<-data.frame(DEBA_count,row.names = 1)

DEBA<-createPao(data=DEBA_count,unitcov=hab,survcov=obs)

is.pao(DEBA)

names(DEBA)
class(DEBA)

DEBA$unitcov
DEBA$survcov

mod1_DEBA<-occMod(model=list(psi~1,p~1),data=DEBA,type="so")
mod2_DEBA<-occMod(model=list(psi~Lat,p~1),data=DEBA,type="so")
mod3_DEBA<-occMod(model=list(psi~Long,p~1),data=DEBA,type="so")
mod4_DEBA<-occMod(model=list(psi~Lat+Long,p~1),data=DEBA,type="so")
mod5_DEBA<-occMod(model=list(psi~Hab,p~1),data=DEBA,type="so")
mod6_DEBA<-occMod(model=list(psi~Hab+Depth,p~1),data=DEBA,type="so")
mod7_DEBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=DEBA,type="so")
mod8_DEBA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=DEBA,type="so")
mod9_DEBA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=DEBA,type="so")
mod10_DEBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DEBA,type="so")
mod11_DEBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DEBA,type="so")
mod12_DEBA<-occMod(model=list(psi~1,p~Effort),data=DEBA,type="so")
mod13_DEBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DEBA,type="so")
mod14_DEBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=DEBA,type="so")
mod15_DEBA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=DEBA,type="so")
mod16_DEBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DEBA,type="so")
mod17_DEBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=DEBA,type="so")
mod18_DEBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DEBA,type="so")
mod19_DEBA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DEBA,type="so")
mod20_DEBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=DEBA,type="so")

DEBA_models<-list(mod1_DEBA,mod2_DEBA,mod3_DEBA,mod4_DEBA,mod5_DEBA,mod6_DEBA,mod7_DEBA,mod8_DEBA,mod9_DEBA,mod10_DEBA,mod11_DEBA,mod12_DEBA,mod13_DEBA,mod14_DEBA,mod15_DEBA,mod16_DEBA,mod17_DEBA,mod18_DEBA,mod19_DEBA,mod20_DEBA)
DEBA_results<-createAicTable(DEBA_models)
summary(DEBA_results)
capture.output(DEBA_results,file="nwhi_DEBA.txt")

write.table((DEBA_results[["table"]]),file = "nwhi_DEBA_AICTable.csv",sep = ",")

DEBA.psi.ma<-modAvg(aic.tab=DEBA_results,param="psi",index = 1:nrow(DEBA_results$table),conf = 0.95,predict = F,global_nwhi)
DEBA.p.ma<-modAvg(aic.tab=DEBA_results,param="p",index = 1:nrow(DEBA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(DEBA.psi.ma,file="nwhi_DEBA_psi.csv",sep=",")
write.table(DEBA.p.ma,file="nwhi_DEBA_p.csv",sep=",")

###########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/DEMA")
getwd()

DEMA_count<-read.csv("DEMA_count.csv")

DEMA_count<-data.frame(DEMA_count,row.names = 1)

DEMA<-createPao(data=DEMA_count,unitcov=hab,survcov=obs)

is.pao(DEMA)

names(DEMA)
class(DEMA)

DEMA$unitcov
DEMA$survcov

mod1_DEMA<-occMod(model=list(psi~1,p~1),data=DEMA,type="so")
mod2_DEMA<-occMod(model=list(psi~Lat,p~1),data=DEMA,type="so")
mod3_DEMA<-occMod(model=list(psi~Long,p~1),data=DEMA,type="so")
mod4_DEMA<-occMod(model=list(psi~Lat+Long,p~1),data=DEMA,type="so")
mod5_DEMA<-occMod(model=list(psi~Hab,p~1),data=DEMA,type="so")
mod6_DEMA<-occMod(model=list(psi~Hab+Depth,p~1),data=DEMA,type="so")
mod7_DEMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=DEMA,type="so")
mod8_DEMA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=DEMA,type="so")
mod9_DEMA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=DEMA,type="so")
mod10_DEMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DEMA,type="so")
mod11_DEMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DEMA,type="so")
mod12_DEMA<-occMod(model=list(psi~1,p~Effort),data=DEMA,type="so")
mod13_DEMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DEMA,type="so")
mod14_DEMA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=DEMA,type="so")
mod15_DEMA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=DEMA,type="so")
mod16_DEMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DEMA,type="so")
mod17_DEMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=DEMA,type="so")
mod18_DEMA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DEMA,type="so")
mod19_DEMA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DEMA,type="so")
mod20_DEMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=DEMA,type="so")

DEMA_models<-list(mod1_DEMA,mod2_DEMA,mod3_DEMA,mod4_DEMA,mod5_DEMA,mod6_DEMA,mod7_DEMA,mod8_DEMA,mod9_DEMA,mod10_DEMA,mod11_DEMA,mod12_DEMA,mod13_DEMA,mod14_DEMA,mod15_DEMA,mod16_DEMA,mod17_DEMA,mod18_DEMA,mod19_DEMA,mod20_DEMA)
DEMA_results<-createAicTable(DEMA_models)
summary(DEMA_results)
capture.output(DEMA_results,file="nwhi_DEMA.txt")

write.table((DEMA_results[["table"]]),file = "nwhi_DEMA_AICTable.csv",sep = ",")

DEMA.psi.ma<-modAvg(aic.tab=DEMA_results,param="psi",index = 1:nrow(DEMA_results$table),conf = 0.95,predict = F,global_nwhi)
DEMA.p.ma<-modAvg(aic.tab=DEMA_results,param="p",index = 1:nrow(DEMA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(DEMA.psi.ma,file="nwhi_DEMA_psi.csv",sep=",")
write.table(DEMA.p.ma,file="nwhi_DEMA_p.csv",sep=",")

#########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/DIHO")
getwd()

DIHO_count<-read.csv("DIHO_count.csv")

DIHO_count<-data.frame(DIHO_count,row.names = 1)

DIHO<-createPao(data=DIHO_count,unitcov=hab,survcov=obs)

is.pao(DIHO)

names(DIHO)
class(DIHO)

DIHO$unitcov
DIHO$survcov

mod1_DIHO<-occMod(model=list(psi~1,p~1),data=DIHO,type="so")
mod2_DIHO<-occMod(model=list(psi~Lat,p~1),data=DIHO,type="so")
mod3_DIHO<-occMod(model=list(psi~Long,p~1),data=DIHO,type="so")
mod4_DIHO<-occMod(model=list(psi~Lat+Long,p~1),data=DIHO,type="so")
mod5_DIHO<-occMod(model=list(psi~Hab,p~1),data=DIHO,type="so")
mod6_DIHO<-occMod(model=list(psi~Hab+Depth,p~1),data=DIHO,type="so")
mod7_DIHO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=DIHO,type="so")
mod8_DIHO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=DIHO,type="so")
mod9_DIHO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=DIHO,type="so")
mod10_DIHO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DIHO,type="so")
mod11_DIHO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DIHO,type="so")
mod12_DIHO<-occMod(model=list(psi~1,p~Effort),data=DIHO,type="so")
mod13_DIHO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DIHO,type="so")
mod14_DIHO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=DIHO,type="so")
mod15_DIHO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=DIHO,type="so")
mod16_DIHO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DIHO,type="so")
mod17_DIHO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=DIHO,type="so")
mod18_DIHO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DIHO,type="so")
mod19_DIHO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DIHO,type="so")
mod20_DIHO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=DIHO,type="so")

DIHO_models<-list(mod1_DIHO,mod2_DIHO,mod3_DIHO,mod4_DIHO,mod5_DIHO,mod6_DIHO,mod7_DIHO,mod8_DIHO,mod9_DIHO,mod10_DIHO,mod11_DIHO,mod12_DIHO,mod13_DIHO,mod14_DIHO,mod15_DIHO,mod16_DIHO,mod17_DIHO,mod18_DIHO,mod19_DIHO,mod20_DIHO)
DIHO_results<-createAicTable(DIHO_models)
summary(DIHO_results)
capture.output(DIHO_results,file="nwhi_DIHO.txt")

write.table((DIHO_results[["table"]]),file = "nwhi_DIHO_AICTable.csv",sep = ",")

DIHO.psi.ma<-modAvg(aic.tab=DIHO_results,param="psi",index = 1:nrow(DIHO_results$table),conf = 0.95,predict = F,global_nwhi)
DIHO.p.ma<-modAvg(aic.tab=DIHO_results,param="p",index = 1:nrow(DIHO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(DIHO.psi.ma,file="nwhi_DIHO_psi.csv",sep=",")
write.table(DIHO.p.ma,file="nwhi_DIHO_p.csv",sep=",")

##############################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/DIHY")
getwd()

DIHY_count<-read.csv("DIHY_count.csv")

DIHY_count<-data.frame(DIHY_count,row.names = 1)

DIHY<-createPao(data=DIHY_count,unitcov=hab,survcov=obs)

is.pao(DIHY)

names(DIHY)
class(DIHY)

DIHY$unitcov
DIHY$survcov

mod1_DIHY<-occMod(model=list(psi~1,p~1),data=DIHY,type="so")
mod2_DIHY<-occMod(model=list(psi~Lat,p~1),data=DIHY,type="so")
mod3_DIHY<-occMod(model=list(psi~Long,p~1),data=DIHY,type="so")
mod4_DIHY<-occMod(model=list(psi~Lat+Long,p~1),data=DIHY,type="so")
mod5_DIHY<-occMod(model=list(psi~Hab,p~1),data=DIHY,type="so")
mod6_DIHY<-occMod(model=list(psi~Hab+Depth,p~1),data=DIHY,type="so")
mod7_DIHY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=DIHY,type="so")
mod8_DIHY<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=DIHY,type="so")
mod9_DIHY<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=DIHY,type="so")
mod10_DIHY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DIHY,type="so")
mod11_DIHY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DIHY,type="so")
mod12_DIHY<-occMod(model=list(psi~1,p~Effort),data=DIHY,type="so")
mod13_DIHY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DIHY,type="so")
mod14_DIHY<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=DIHY,type="so")
mod15_DIHY<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=DIHY,type="so")
mod16_DIHY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=DIHY,type="so")
mod17_DIHY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=DIHY,type="so")
mod18_DIHY<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=DIHY,type="so")
mod19_DIHY<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=DIHY,type="so")
mod20_DIHY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=DIHY,type="so")

DIHY_models<-list(mod1_DIHY,mod2_DIHY,mod3_DIHY,mod4_DIHY,mod5_DIHY,mod6_DIHY,mod7_DIHY,mod8_DIHY,mod9_DIHY,mod10_DIHY,mod11_DIHY,mod12_DIHY,mod13_DIHY,mod14_DIHY,mod15_DIHY,mod16_DIHY,mod17_DIHY,mod18_DIHY,mod19_DIHY,mod20_DIHY)
DIHY_results<-createAicTable(DIHY_models)
summary(DIHY_results)
capture.output(DIHY_results,file="nwhi_DIHY.txt")

write.table((DIHY_results[["table"]]),file = "nwhi_DIHY_AICTable.csv",sep = ",")

DIHY.psi.ma<-modAvg(aic.tab=DIHY_results,param="psi",index = 1:nrow(DIHY_results$table),conf = 0.95,predict = F,global_nwhi)
DIHY.p.ma<-modAvg(aic.tab=DIHY_results,param="p",index = 1:nrow(DIHY_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(DIHY.psi.ma,file="nwhi_DIHY_psi.csv",sep=",")
write.table(DIHY.p.ma,file="nwhi_DIHY_p.csv",sep=",")

###########################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ELBI")
getwd()

ELBI_count<-read.csv("ELBI_count.csv")

ELBI_count<-data.frame(ELBI_count,row.names = 1)

ELBI<-createPao(data=ELBI_count,unitcov=hab,survcov=obs)

is.pao(ELBI)

names(ELBI)
class(ELBI)

ELBI$unitcov
ELBI$survcov

mod1_ELBI<-occMod(model=list(psi~1,p~1),data=ELBI,type="so")
mod2_ELBI<-occMod(model=list(psi~Lat,p~1),data=ELBI,type="so")
mod3_ELBI<-occMod(model=list(psi~Long,p~1),data=ELBI,type="so")
mod4_ELBI<-occMod(model=list(psi~Lat+Long,p~1),data=ELBI,type="so")
mod5_ELBI<-occMod(model=list(psi~Hab,p~1),data=ELBI,type="so")
mod6_ELBI<-occMod(model=list(psi~Hab+Depth,p~1),data=ELBI,type="so")
mod7_ELBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ELBI,type="so")
mod8_ELBI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ELBI,type="so")
mod9_ELBI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ELBI,type="so")
mod10_ELBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ELBI,type="so")
mod11_ELBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ELBI,type="so")
mod12_ELBI<-occMod(model=list(psi~1,p~Effort),data=ELBI,type="so")
mod13_ELBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ELBI,type="so")
mod14_ELBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ELBI,type="so")
mod15_ELBI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ELBI,type="so")
mod16_ELBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ELBI,type="so")
mod17_ELBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ELBI,type="so")
mod18_ELBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ELBI,type="so")
mod19_ELBI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ELBI,type="so")
mod20_ELBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ELBI,type="so")

ELBI_models<-list(mod1_ELBI,mod2_ELBI,mod3_ELBI,mod4_ELBI,mod5_ELBI,mod6_ELBI,mod7_ELBI,mod8_ELBI,mod9_ELBI,mod10_ELBI,mod11_ELBI,mod12_ELBI,mod13_ELBI,mod14_ELBI,mod15_ELBI,mod16_ELBI,mod17_ELBI,mod18_ELBI,mod19_ELBI,mod20_ELBI)
ELBI_results<-createAicTable(ELBI_models)
summary(ELBI_results)
capture.output(ELBI_results,file="nwhi_ELBI.txt")

write.table((ELBI_results[["table"]]),file = "nwhi_ELBI_AICTable.csv",sep = ",")

ELBI.psi.ma<-modAvg(aic.tab=ELBI_results,param="psi",index = 1:nrow(ELBI_results$table),conf = 0.95,predict = F,global_nwhi)
ELBI.p.ma<-modAvg(aic.tab=ELBI_results,param="p",index = 1:nrow(ELBI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ELBI.psi.ma,file="nwhi_ELBI_psi.csv",sep=",")
write.table(ELBI.p.ma,file="nwhi_ELBI_p.csv",sep=",")

##########################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ENPA")
getwd()

ENPA_count<-read.csv("ENPA_count.csv")

ENPA_count<-data.frame(ENPA_count,row.names = 1)

ENPA<-createPao(data=ENPA_count,unitcov=hab,survcov=obs)

is.pao(ENPA)

names(ENPA)
class(ENPA)

ENPA$unitcov
ENPA$survcov

mod1_ENPA<-occMod(model=list(psi~1,p~1),data=ENPA,type="so")
mod2_ENPA<-occMod(model=list(psi~Lat,p~1),data=ENPA,type="so")
mod3_ENPA<-occMod(model=list(psi~Long,p~1),data=ENPA,type="so")
mod4_ENPA<-occMod(model=list(psi~Lat+Long,p~1),data=ENPA,type="so")
mod5_ENPA<-occMod(model=list(psi~Hab,p~1),data=ENPA,type="so")
mod6_ENPA<-occMod(model=list(psi~Hab+Depth,p~1),data=ENPA,type="so")
mod7_ENPA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ENPA,type="so")
mod8_ENPA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ENPA,type="so")
mod9_ENPA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ENPA,type="so")
mod10_ENPA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ENPA,type="so")
mod11_ENPA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ENPA,type="so")
mod12_ENPA<-occMod(model=list(psi~1,p~Effort),data=ENPA,type="so")
mod13_ENPA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ENPA,type="so")
mod14_ENPA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ENPA,type="so")
mod15_ENPA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ENPA,type="so")
mod16_ENPA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ENPA,type="so")
mod17_ENPA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ENPA,type="so")
mod18_ENPA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ENPA,type="so")
mod19_ENPA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ENPA,type="so")
mod20_ENPA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ENPA,type="so")

ENPA_models<-list(mod1_ENPA,mod2_ENPA,mod3_ENPA,mod4_ENPA,mod5_ENPA,mod6_ENPA,mod7_ENPA,mod8_ENPA,mod9_ENPA,mod10_ENPA,mod11_ENPA,mod12_ENPA,mod13_ENPA,mod14_ENPA,mod15_ENPA,mod16_ENPA,mod17_ENPA,mod18_ENPA,mod19_ENPA,mod20_ENPA)
ENPA_results<-createAicTable(ENPA_models)
summary(ENPA_results)
capture.output(ENPA_results,file="nwhi_ENPA.txt")

write.table((ENPA_results[["table"]]),file = "nwhi_ENPA_AICTable.csv",sep = ",")

ENPA.psi.ma<-modAvg(aic.tab=ENPA_results,param="psi",index = 1:nrow(ENPA_results$table),conf = 0.95,predict = F,global_nwhi)
ENPA.p.ma<-modAvg(aic.tab=ENPA_results,param="p",index = 1:nrow(ENPA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ENPA.psi.ma,file="nwhi_ENPA_psi.csv",sep=",")
write.table(ENPA.p.ma,file="nwhi_ENPA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ENPU")
getwd()

ENPU_count<-read.csv("ENPU_count.csv")

ENPU_count<-data.frame(ENPU_count,row.names = 1)

ENPU<-createPao(data=ENPU_count,unitcov=hab,survcov=obs)

is.pao(ENPU)

names(ENPU)
class(ENPU)

ENPU$unitcov
ENPU$survcov

mod1_ENPU<-occMod(model=list(psi~1,p~1),data=ENPU,type="so")
mod2_ENPU<-occMod(model=list(psi~Lat,p~1),data=ENPU,type="so")
mod3_ENPU<-occMod(model=list(psi~Long,p~1),data=ENPU,type="so")
mod4_ENPU<-occMod(model=list(psi~Lat+Long,p~1),data=ENPU,type="so")
mod5_ENPU<-occMod(model=list(psi~Hab,p~1),data=ENPU,type="so")
mod6_ENPU<-occMod(model=list(psi~Hab+Depth,p~1),data=ENPU,type="so")
mod7_ENPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ENPU,type="so")
mod8_ENPU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ENPU,type="so")
mod9_ENPU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ENPU,type="so")
mod10_ENPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ENPU,type="so")
mod11_ENPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ENPU,type="so")
mod12_ENPU<-occMod(model=list(psi~1,p~Effort),data=ENPU,type="so")
mod13_ENPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ENPU,type="so")
mod14_ENPU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ENPU,type="so")
mod15_ENPU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ENPU,type="so")
mod16_ENPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ENPU,type="so")
mod17_ENPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ENPU,type="so")
mod18_ENPU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ENPU,type="so")
mod19_ENPU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ENPU,type="so")
mod20_ENPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ENPU,type="so")

ENPU_models<-list(mod1_ENPU,mod2_ENPU,mod3_ENPU,mod4_ENPU,mod5_ENPU,mod6_ENPU,mod7_ENPU,mod8_ENPU,mod9_ENPU,mod10_ENPU,mod11_ENPU,mod12_ENPU,mod13_ENPU,mod14_ENPU,mod15_ENPU,mod16_ENPU,mod17_ENPU,mod18_ENPU,mod19_ENPU,mod20_ENPU)
ENPU_results<-createAicTable(ENPU_models)
summary(ENPU_results)
capture.output(ENPU_results,file="nwhi_ENPU.txt")

write.table((ENPU_results[["table"]]),file = "nwhi_ENPU_AICTable.csv",sep = ",")

ENPU.psi.ma<-modAvg(aic.tab=ENPU_results,param="psi",index = 1:nrow(ENPU_results$table),conf = 0.95,predict = F,global_nwhi)
ENPU.p.ma<-modAvg(aic.tab=ENPU_results,param="p",index = 1:nrow(ENPU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ENPU.psi.ma,file="nwhi_ENPU_psi.csv",sep=",")
write.table(ENPU.p.ma,file="nwhi_ENPU_p.csv",sep=",")

#########################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/EPIN")
getwd()

EPIN_count<-read.csv("EPIN_count.csv")

EPIN_count<-data.frame(EPIN_count,row.names = 1)

EPIN<-createPao(data=EPIN_count,unitcov=hab,survcov=obs)

is.pao(EPIN)

names(EPIN)
class(EPIN)

EPIN$unitcov
EPIN$survcov

mod1_EPIN<-occMod(model=list(psi~1,p~1),data=EPIN,type="so")
mod2_EPIN<-occMod(model=list(psi~Lat,p~1),data=EPIN,type="so")
mod3_EPIN<-occMod(model=list(psi~Long,p~1),data=EPIN,type="so")
mod4_EPIN<-occMod(model=list(psi~Lat+Long,p~1),data=EPIN,type="so")
mod5_EPIN<-occMod(model=list(psi~Hab,p~1),data=EPIN,type="so")
mod6_EPIN<-occMod(model=list(psi~Hab+Depth,p~1),data=EPIN,type="so")
mod7_EPIN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=EPIN,type="so")
mod8_EPIN<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=EPIN,type="so")
mod9_EPIN<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=EPIN,type="so")
mod10_EPIN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EPIN,type="so")
mod11_EPIN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EPIN,type="so")
mod12_EPIN<-occMod(model=list(psi~1,p~Effort),data=EPIN,type="so")
mod13_EPIN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EPIN,type="so")
mod14_EPIN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=EPIN,type="so")
mod15_EPIN<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=EPIN,type="so")
mod16_EPIN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EPIN,type="so")
mod17_EPIN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=EPIN,type="so")
mod18_EPIN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EPIN,type="so")
mod19_EPIN<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EPIN,type="so")
mod20_EPIN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=EPIN,type="so")

EPIN_models<-list(mod1_EPIN,mod2_EPIN,mod3_EPIN,mod4_EPIN,mod5_EPIN,mod6_EPIN,mod7_EPIN,mod8_EPIN,mod9_EPIN,mod10_EPIN,mod11_EPIN,mod12_EPIN,mod13_EPIN,mod14_EPIN,mod15_EPIN,mod16_EPIN,mod17_EPIN,mod18_EPIN,mod19_EPIN,mod20_EPIN)
EPIN_results<-createAicTable(EPIN_models)
summary(EPIN_results)
capture.output(EPIN_results,file="nwhi_EPIN.txt")

write.table((EPIN_results[["table"]]),file = "nwhi_EPIN_AICTable.csv",sep = ",")

EPIN.psi.ma<-modAvg(aic.tab=EPIN_results,param="psi",index = 1:nrow(EPIN_results$table),conf = 0.95,predict = F,global_nwhi)
EPIN.p.ma<-modAvg(aic.tab=EPIN_results,param="p",index = 1:nrow(EPIN_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(EPIN.psi.ma,file="nwhi_EPIN_psi.csv",sep=",")
write.table(EPIN.p.ma,file="nwhi_EPIN_p.csv",sep=",")

#################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/EPQU")
getwd()

EPQU_count<-read.csv("EPQU_count.csv")

EPQU_count<-data.frame(EPQU_count,row.names = 1)

EPQU<-createPao(data=EPQU_count,unitcov=hab,survcov=obs)

is.pao(EPQU)

names(EPQU)
class(EPQU)

EPQU$unitcov
EPQU$survcov

mod1_EPQU<-occMod(model=list(psi~1,p~1),data=EPQU,type="so")
mod2_EPQU<-occMod(model=list(psi~Lat,p~1),data=EPQU,type="so")
mod3_EPQU<-occMod(model=list(psi~Long,p~1),data=EPQU,type="so")
mod4_EPQU<-occMod(model=list(psi~Lat+Long,p~1),data=EPQU,type="so")
mod5_EPQU<-occMod(model=list(psi~Hab,p~1),data=EPQU,type="so")
mod6_EPQU<-occMod(model=list(psi~Hab+Depth,p~1),data=EPQU,type="so")
mod7_EPQU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=EPQU,type="so")
mod8_EPQU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=EPQU,type="so")
mod9_EPQU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=EPQU,type="so")
mod10_EPQU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EPQU,type="so")
mod11_EPQU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EPQU,type="so")
mod12_EPQU<-occMod(model=list(psi~1,p~Effort),data=EPQU,type="so")
mod13_EPQU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EPQU,type="so")
mod14_EPQU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=EPQU,type="so")
mod15_EPQU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=EPQU,type="so")
mod16_EPQU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EPQU,type="so")
mod17_EPQU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=EPQU,type="so")
mod18_EPQU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EPQU,type="so")
mod19_EPQU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EPQU,type="so")
mod20_EPQU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=EPQU,type="so")

EPQU_models<-list(mod1_EPQU,mod2_EPQU,mod3_EPQU,mod4_EPQU,mod5_EPQU,mod6_EPQU,mod7_EPQU,mod8_EPQU,mod9_EPQU,mod10_EPQU,mod11_EPQU,mod12_EPQU,mod13_EPQU,mod14_EPQU,mod15_EPQU,mod16_EPQU,mod17_EPQU,mod18_EPQU,mod19_EPQU,mod20_EPQU)
EPQU_results<-createAicTable(EPQU_models)
summary(EPQU_results)
capture.output(EPQU_results,file="nwhi_EPQU.txt")

write.table((EPQU_results[["table"]]),file = "nwhi_EPQU_AICTable.csv",sep = ",")

EPQU.psi.ma<-modAvg(aic.tab=EPQU_results,param="psi",index = 1:nrow(EPQU_results$table),conf = 0.95,predict = F,global_nwhi)
EPQU.p.ma<-modAvg(aic.tab=EPQU_results,param="p",index = 1:nrow(EPQU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(EPQU.psi.ma,file="nwhi_EPQU_psi.csv",sep=",")
write.table(EPQU.p.ma,file="nwhi_EPQU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/EUAF")
getwd()

EUAF_count<-read.csv("EUAF_count.csv")

EUAF_count<-data.frame(EUAF_count,row.names = 1)

EUAF<-createPao(data=EUAF_count,unitcov=hab,survcov=obs)

is.pao(EUAF)

names(EUAF)
class(EUAF)

EUAF$unitcov
EUAF$survcov

mod1_EUAF<-occMod(model=list(psi~1,p~1),data=EUAF,type="so")
mod2_EUAF<-occMod(model=list(psi~Lat,p~1),data=EUAF,type="so")
mod3_EUAF<-occMod(model=list(psi~Long,p~1),data=EUAF,type="so")
mod4_EUAF<-occMod(model=list(psi~Lat+Long,p~1),data=EUAF,type="so")
mod5_EUAF<-occMod(model=list(psi~Hab,p~1),data=EUAF,type="so")
mod6_EUAF<-occMod(model=list(psi~Hab+Depth,p~1),data=EUAF,type="so")
mod7_EUAF<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=EUAF,type="so")
mod8_EUAF<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=EUAF,type="so")
mod9_EUAF<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=EUAF,type="so")
mod10_EUAF<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EUAF,type="so")
mod11_EUAF<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EUAF,type="so")
mod12_EUAF<-occMod(model=list(psi~1,p~Effort),data=EUAF,type="so")
mod13_EUAF<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EUAF,type="so")
mod14_EUAF<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=EUAF,type="so")
mod15_EUAF<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=EUAF,type="so")
mod16_EUAF<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EUAF,type="so")
mod17_EUAF<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=EUAF,type="so")
mod18_EUAF<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EUAF,type="so")
mod19_EUAF<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EUAF,type="so")
mod20_EUAF<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=EUAF,type="so")

EUAF_models<-list(mod1_EUAF,mod2_EUAF,mod3_EUAF,mod4_EUAF,mod5_EUAF,mod6_EUAF,mod7_EUAF,mod8_EUAF,mod9_EUAF,mod10_EUAF,mod11_EUAF,mod12_EUAF,mod13_EUAF,mod14_EUAF,mod15_EUAF,mod16_EUAF,mod17_EUAF,mod18_EUAF,mod19_EUAF,mod20_EUAF)
EUAF_results<-createAicTable(EUAF_models)
summary(EUAF_results)
capture.output(EUAF_results,file="nwhi_EUAF.txt")

write.table((EUAF_results[["table"]]),file = "nwhi_EUAF_AICTable.csv",sep = ",")

EUAF.psi.ma<-modAvg(aic.tab=EUAF_results,param="psi",index = 1:nrow(EUAF_results$table),conf = 0.95,predict = F,global_nwhi)
EUAF.p.ma<-modAvg(aic.tab=EUAF_results,param="p",index = 1:nrow(EUAF_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(EUAF.psi.ma,file="nwhi_EUAF_psi.csv",sep=",")
write.table(EUAF.p.ma,file="nwhi_EUAF_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/EVAC")
getwd()

EVAC_count<-read.csv("EVAC_count.csv")

EVAC_count<-data.frame(EVAC_count,row.names = 1)

EVAC<-createPao(data=EVAC_count,unitcov=hab,survcov=obs)

is.pao(EVAC)

names(EVAC)
class(EVAC)

EVAC$unitcov
EVAC$survcov

mod1_EVAC<-occMod(model=list(psi~1,p~1),data=EVAC,type="so")
mod2_EVAC<-occMod(model=list(psi~Lat,p~1),data=EVAC,type="so")
mod3_EVAC<-occMod(model=list(psi~Long,p~1),data=EVAC,type="so")
mod4_EVAC<-occMod(model=list(psi~Lat+Long,p~1),data=EVAC,type="so")
mod5_EVAC<-occMod(model=list(psi~Hab,p~1),data=EVAC,type="so")
mod6_EVAC<-occMod(model=list(psi~Hab+Depth,p~1),data=EVAC,type="so")
mod7_EVAC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=EVAC,type="so")
mod8_EVAC<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=EVAC,type="so")
mod9_EVAC<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=EVAC,type="so")
mod10_EVAC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EVAC,type="so")
mod11_EVAC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EVAC,type="so")
mod12_EVAC<-occMod(model=list(psi~1,p~Effort),data=EVAC,type="so")
mod13_EVAC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EVAC,type="so")
mod14_EVAC<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=EVAC,type="so")
mod15_EVAC<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=EVAC,type="so")
mod16_EVAC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EVAC,type="so")
mod17_EVAC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=EVAC,type="so")
mod18_EVAC<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EVAC,type="so")
mod19_EVAC<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EVAC,type="so")
mod20_EVAC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=EVAC,type="so")

EVAC_models<-list(mod1_EVAC,mod2_EVAC,mod3_EVAC,mod4_EVAC,mod5_EVAC,mod6_EVAC,mod7_EVAC,mod8_EVAC,mod9_EVAC,mod10_EVAC,mod11_EVAC,mod12_EVAC,mod13_EVAC,mod14_EVAC,mod15_EVAC,mod16_EVAC,mod17_EVAC,mod18_EVAC,mod19_EVAC,mod20_EVAC)
EVAC_results<-createAicTable(EVAC_models)
summary(EVAC_results)
capture.output(EVAC_results,file="nwhi_EVAC.txt")

write.table((EVAC_results[["table"]]),file = "nwhi_EVAC_AICTable.csv",sep = ",")

EVAC.psi.ma<-modAvg(aic.tab=EVAC_results,param="psi",index = 1:nrow(EVAC_results$table),conf = 0.95,predict = F,global_nwhi)
EVAC.p.ma<-modAvg(aic.tab=EVAC_results,param="p",index = 1:nrow(EVAC_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(EVAC.psi.ma,file="nwhi_EVAC_psi.csv",sep=",")
write.table(EVAC.p.ma,file="nwhi_EVAC_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/EXBR")
getwd()

EXBR_count<-read.csv("EXBR_count.csv")

EXBR_count<-data.frame(EXBR_count,row.names = 1)

EXBR<-createPao(data=EXBR_count,unitcov=hab,survcov=obs)

is.pao(EXBR)

names(EXBR)
class(EXBR)

EXBR$unitcov
EXBR$survcov

mod1_EXBR<-occMod(model=list(psi~1,p~1),data=EXBR,type="so")
mod2_EXBR<-occMod(model=list(psi~Lat,p~1),data=EXBR,type="so")
mod3_EXBR<-occMod(model=list(psi~Long,p~1),data=EXBR,type="so")
mod4_EXBR<-occMod(model=list(psi~Lat+Long,p~1),data=EXBR,type="so")
mod5_EXBR<-occMod(model=list(psi~Hab,p~1),data=EXBR,type="so")
mod6_EXBR<-occMod(model=list(psi~Hab+Depth,p~1),data=EXBR,type="so")
mod7_EXBR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=EXBR,type="so")
mod8_EXBR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=EXBR,type="so")
mod9_EXBR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=EXBR,type="so")
mod10_EXBR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EXBR,type="so")
mod11_EXBR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EXBR,type="so")
mod12_EXBR<-occMod(model=list(psi~1,p~Effort),data=EXBR,type="so")
mod13_EXBR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EXBR,type="so")
mod14_EXBR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=EXBR,type="so")
mod15_EXBR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=EXBR,type="so")
mod16_EXBR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=EXBR,type="so")
mod17_EXBR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=EXBR,type="so")
mod18_EXBR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=EXBR,type="so")
mod19_EXBR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=EXBR,type="so")
mod20_EXBR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=EXBR,type="so")

EXBR_models<-list(mod1_EXBR,mod2_EXBR,mod3_EXBR,mod4_EXBR,mod5_EXBR,mod6_EXBR,mod7_EXBR,mod8_EXBR,mod9_EXBR,mod10_EXBR,mod11_EXBR,mod12_EXBR,mod13_EXBR,mod14_EXBR,mod15_EXBR,mod16_EXBR,mod17_EXBR,mod18_EXBR,mod19_EXBR,mod20_EXBR)
EXBR_results<-createAicTable(EXBR_models)
summary(EXBR_results)
capture.output(EXBR_results,file="nwhi_EXBR.txt")

write.table((EXBR_results[["table"]]),file = "nwhi_EXBR_AICTable.csv",sep = ",")

EXBR.psi.ma<-modAvg(aic.tab=EXBR_results,param="psi",index = 1:nrow(EXBR_results$table),conf = 0.95,predict = F,global_nwhi)
EXBR.p.ma<-modAvg(aic.tab=EXBR_results,param="p",index = 1:nrow(EXBR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(EXBR.psi.ma,file="nwhi_EXBR_psi.csv",sep=",")
write.table(EXBR.p.ma,file="nwhi_EXBR_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/FICO")
getwd()

FICO_count<-read.csv("FICO_count.csv")

FICO_count<-data.frame(FICO_count,row.names = 1)

FICO<-createPao(data=FICO_count,unitcov=hab,survcov=obs)

is.pao(FICO)

names(FICO)
class(FICO)

FICO$unitcov
FICO$survcov

mod1_FICO<-occMod(model=list(psi~1,p~1),data=FICO,type="so")
mod2_FICO<-occMod(model=list(psi~Lat,p~1),data=FICO,type="so")
mod3_FICO<-occMod(model=list(psi~Long,p~1),data=FICO,type="so")
mod4_FICO<-occMod(model=list(psi~Lat+Long,p~1),data=FICO,type="so")
mod5_FICO<-occMod(model=list(psi~Hab,p~1),data=FICO,type="so")
mod6_FICO<-occMod(model=list(psi~Hab+Depth,p~1),data=FICO,type="so")
mod7_FICO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=FICO,type="so")
mod8_FICO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=FICO,type="so")
mod9_FICO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=FICO,type="so")
mod10_FICO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FICO,type="so")
mod11_FICO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FICO,type="so")
mod12_FICO<-occMod(model=list(psi~1,p~Effort),data=FICO,type="so")
mod13_FICO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FICO,type="so")
mod14_FICO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=FICO,type="so")
mod15_FICO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=FICO,type="so")
mod16_FICO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FICO,type="so")
mod17_FICO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=FICO,type="so")
mod18_FICO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FICO,type="so")
mod19_FICO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FICO,type="so")
mod20_FICO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=FICO,type="so")

FICO_models<-list(mod1_FICO,mod2_FICO,mod3_FICO,mod4_FICO,mod5_FICO,mod6_FICO,mod7_FICO,mod8_FICO,mod9_FICO,mod10_FICO,mod11_FICO,mod12_FICO,mod13_FICO,mod14_FICO,mod15_FICO,mod16_FICO,mod17_FICO,mod18_FICO,mod19_FICO,mod20_FICO)
FICO_results<-createAicTable(FICO_models)
summary(FICO_results)
capture.output(FICO_results,file="nwhi_FICO.txt")

write.table((FICO_results[["table"]]),file = "nwhi_FICO_AICTable.csv",sep = ",")

FICO.psi.ma<-modAvg(aic.tab=FICO_results,param="psi",index = 1:nrow(FICO_results$table),conf = 0.95,predict = F,global_nwhi)
FICO.p.ma<-modAvg(aic.tab=FICO_results,param="p",index = 1:nrow(FICO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(FICO.psi.ma,file="nwhi_FICO_psi.csv",sep=",")
write.table(FICO.p.ma,file="nwhi_FICO_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/FILE")
getwd()

FILE_count<-read.csv("FILE_count.csv")

FILE_count<-data.frame(FILE_count,row.names = 1)

FILE<-createPao(data=FILE_count,unitcov=hab,survcov=obs)

is.pao(FILE)

names(FILE)
class(FILE)

FILE$unitcov
FILE$survcov

mod1_FILE<-occMod(model=list(psi~1,p~1),data=FILE,type="so")
mod2_FILE<-occMod(model=list(psi~Lat,p~1),data=FILE,type="so")
mod3_FILE<-occMod(model=list(psi~Long,p~1),data=FILE,type="so")
mod4_FILE<-occMod(model=list(psi~Lat+Long,p~1),data=FILE,type="so")
mod5_FILE<-occMod(model=list(psi~Hab,p~1),data=FILE,type="so")
mod6_FILE<-occMod(model=list(psi~Hab+Depth,p~1),data=FILE,type="so")
mod7_FILE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=FILE,type="so")
mod8_FILE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=FILE,type="so")
mod9_FILE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=FILE,type="so")
mod10_FILE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FILE,type="so")
mod11_FILE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FILE,type="so")
mod12_FILE<-occMod(model=list(psi~1,p~Effort),data=FILE,type="so")
mod13_FILE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FILE,type="so")
mod14_FILE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=FILE,type="so")
mod15_FILE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=FILE,type="so")
mod16_FILE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FILE,type="so")
mod17_FILE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=FILE,type="so")
mod18_FILE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FILE,type="so")
mod19_FILE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FILE,type="so")
mod20_FILE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=FILE,type="so")

FILE_models<-list(mod1_FILE,mod2_FILE,mod3_FILE,mod4_FILE,mod5_FILE,mod6_FILE,mod7_FILE,mod8_FILE,mod9_FILE,mod10_FILE,mod11_FILE,mod12_FILE,mod13_FILE,mod14_FILE,mod15_FILE,mod16_FILE,mod17_FILE,mod18_FILE,mod19_FILE,mod20_FILE)
FILE_results<-createAicTable(FILE_models)
summary(FILE_results)
capture.output(FILE_results,file="nwhi_FILE.txt")

write.table((FILE_results[["table"]]),file = "nwhi_FILE_AICTable.csv",sep = ",")

FILE.psi.ma<-modAvg(aic.tab=FILE_results,param="psi",index = 1:nrow(FILE_results$table),conf = 0.95,predict = F,global_nwhi)
FILE.p.ma<-modAvg(aic.tab=FILE_results,param="p",index = 1:nrow(FILE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(FILE.psi.ma,file="nwhi_FILE_psi.csv",sep=",")
write.table(FILE.p.ma,file="nwhi_FILE_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/FISH")
getwd()

FISH_count<-read.csv("FISH_count.csv")

FISH_count<-data.frame(FISH_count,row.names = 1)

FISH<-createPao(data=FISH_count,unitcov=hab,survcov=obs)

is.pao(FISH)

names(FISH)
class(FISH)

FISH$unitcov
FISH$survcov

mod1_FISH<-occMod(model=list(psi~1,p~1),data=FISH,type="so")
mod2_FISH<-occMod(model=list(psi~Lat,p~1),data=FISH,type="so")
mod3_FISH<-occMod(model=list(psi~Long,p~1),data=FISH,type="so")
mod4_FISH<-occMod(model=list(psi~Lat+Long,p~1),data=FISH,type="so")
mod5_FISH<-occMod(model=list(psi~Hab,p~1),data=FISH,type="so")
mod6_FISH<-occMod(model=list(psi~Hab+Depth,p~1),data=FISH,type="so")
mod7_FISH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=FISH,type="so")
mod8_FISH<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=FISH,type="so")
mod9_FISH<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=FISH,type="so")
mod10_FISH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FISH,type="so")
mod11_FISH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FISH,type="so")
mod12_FISH<-occMod(model=list(psi~1,p~Effort),data=FISH,type="so")
mod13_FISH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FISH,type="so")
mod14_FISH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=FISH,type="so")
mod15_FISH<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=FISH,type="so")
mod16_FISH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FISH,type="so")
mod17_FISH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=FISH,type="so")
mod18_FISH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FISH,type="so")
mod19_FISH<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FISH,type="so")
mod20_FISH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=FISH,type="so")

FISH_models<-list(mod1_FISH,mod2_FISH,mod3_FISH,mod4_FISH,mod5_FISH,mod6_FISH,mod7_FISH,mod8_FISH,mod9_FISH,mod10_FISH,mod11_FISH,mod12_FISH,mod13_FISH,mod14_FISH,mod15_FISH,mod16_FISH,mod17_FISH,mod18_FISH,mod19_FISH,mod20_FISH)
FISH_results<-createAicTable(FISH_models)
summary(FISH_results)
capture.output(FISH_results,file="nwhi_FISH.txt")

write.table((FISH_results[["table"]]),file = "nwhi_FISH_AICTable.csv",sep = ",")

FISH.psi.ma<-modAvg(aic.tab=FISH_results,param="psi",index = 1:nrow(FISH_results$table),conf = 0.95,predict = F,global_nwhi)
FISH.p.ma<-modAvg(aic.tab=FISH_results,param="p",index = 1:nrow(FISH_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(FISH.psi.ma,file="nwhi_FISH_psi.csv",sep=",")
write.table(FISH.p.ma,file="nwhi_FISH_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/FOFL")
getwd()

FOFL_count<-read.csv("FOFL_count.csv")

FOFL_count<-data.frame(FOFL_count,row.names = 1)

FOFL<-createPao(data=FOFL_count,unitcov=hab,survcov=obs)

is.pao(FOFL)

names(FOFL)
class(FOFL)

FOFL$unitcov
FOFL$survcov

mod1_FOFL<-occMod(model=list(psi~1,p~1),data=FOFL,type="so")
mod2_FOFL<-occMod(model=list(psi~Lat,p~1),data=FOFL,type="so")
mod3_FOFL<-occMod(model=list(psi~Long,p~1),data=FOFL,type="so")
mod4_FOFL<-occMod(model=list(psi~Lat+Long,p~1),data=FOFL,type="so")
mod5_FOFL<-occMod(model=list(psi~Hab,p~1),data=FOFL,type="so")
mod6_FOFL<-occMod(model=list(psi~Hab+Depth,p~1),data=FOFL,type="so")
mod7_FOFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=FOFL,type="so")
mod8_FOFL<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=FOFL,type="so")
mod9_FOFL<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=FOFL,type="so")
mod10_FOFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FOFL,type="so")
mod11_FOFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FOFL,type="so")
mod12_FOFL<-occMod(model=list(psi~1,p~Effort),data=FOFL,type="so")
mod13_FOFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FOFL,type="so")
mod14_FOFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=FOFL,type="so")
mod15_FOFL<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=FOFL,type="so")
mod16_FOFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FOFL,type="so")
mod17_FOFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=FOFL,type="so")
mod18_FOFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FOFL,type="so")
mod19_FOFL<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FOFL,type="so")
mod20_FOFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=FOFL,type="so")

FOFL_models<-list(mod1_FOFL,mod2_FOFL,mod3_FOFL,mod4_FOFL,mod5_FOFL,mod6_FOFL,mod7_FOFL,mod8_FOFL,mod9_FOFL,mod10_FOFL,mod11_FOFL,mod12_FOFL,mod13_FOFL,mod14_FOFL,mod15_FOFL,mod16_FOFL,mod17_FOFL,mod18_FOFL,mod19_FOFL,mod20_FOFL)
FOFL_results<-createAicTable(FOFL_models)
summary(FOFL_results)
capture.output(FOFL_results,file="nwhi_FOFL.txt")

write.table((FOFL_results[["table"]]),file = "nwhi_FOFL_AICTable.csv",sep = ",")

FOFL.psi.ma<-modAvg(aic.tab=FOFL_results,param="psi",index = 1:nrow(FOFL_results$table),conf = 0.95,predict = F,global_nwhi)
FOFL.p.ma<-modAvg(aic.tab=FOFL_results,param="p",index = 1:nrow(FOFL_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(FOFL.psi.ma,file="nwhi_FOFL_psi.csv",sep=",")
write.table(FOFL.p.ma,file="nwhi_FOFL_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/FOLO")
getwd()

FOLO_count<-read.csv("FOLO_count.csv")

FOLO_count<-data.frame(FOLO_count,row.names = 1)

FOLO<-createPao(data=FOLO_count,unitcov=hab,survcov=obs)

is.pao(FOLO)

names(FOLO)
class(FOLO)

FOLO$unitcov
FOLO$survcov

mod1_FOLO<-occMod(model=list(psi~1,p~1),data=FOLO,type="so")
mod2_FOLO<-occMod(model=list(psi~Lat,p~1),data=FOLO,type="so")
mod3_FOLO<-occMod(model=list(psi~Long,p~1),data=FOLO,type="so")
mod4_FOLO<-occMod(model=list(psi~Lat+Long,p~1),data=FOLO,type="so")
mod5_FOLO<-occMod(model=list(psi~Hab,p~1),data=FOLO,type="so")
mod6_FOLO<-occMod(model=list(psi~Hab+Depth,p~1),data=FOLO,type="so")
mod7_FOLO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=FOLO,type="so")
mod8_FOLO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=FOLO,type="so")
mod9_FOLO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=FOLO,type="so")
mod10_FOLO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FOLO,type="so")
mod11_FOLO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FOLO,type="so")
mod12_FOLO<-occMod(model=list(psi~1,p~Effort),data=FOLO,type="so")
mod13_FOLO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FOLO,type="so")
mod14_FOLO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=FOLO,type="so")
mod15_FOLO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=FOLO,type="so")
mod16_FOLO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=FOLO,type="so")
mod17_FOLO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=FOLO,type="so")
mod18_FOLO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=FOLO,type="so")
mod19_FOLO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=FOLO,type="so")
mod20_FOLO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=FOLO,type="so")

FOLO_models<-list(mod1_FOLO,mod2_FOLO,mod3_FOLO,mod4_FOLO,mod5_FOLO,mod6_FOLO,mod7_FOLO,mod8_FOLO,mod9_FOLO,mod10_FOLO,mod11_FOLO,mod12_FOLO,mod13_FOLO,mod14_FOLO,mod15_FOLO,mod16_FOLO,mod17_FOLO,mod18_FOLO,mod19_FOLO,mod20_FOLO)
FOLO_results<-createAicTable(FOLO_models)
summary(FOLO_results)
capture.output(FOLO_results,file="nwhi_FOLO.txt")

write.table((FOLO_results[["table"]]),file = "nwhi_FOLO_AICTable.csv",sep = ",")

FOLO.psi.ma<-modAvg(aic.tab=FOLO_results,param="psi",index = 1:nrow(FOLO_results$table),conf = 0.95,predict = F,global_nwhi)
FOLO.p.ma<-modAvg(aic.tab=FOLO_results,param="p",index = 1:nrow(FOLO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(FOLO.psi.ma,file="nwhi_FOLO_psi.csv",sep=",")
write.table(FOLO.p.ma,file="nwhi_FOLO_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GEPE")
getwd()

GEPE_count<-read.csv("GEPE_count.csv")

GEPE_count<-data.frame(GEPE_count,row.names = 1)

GEPE<-createPao(data=GEPE_count,unitcov=hab,survcov=obs)

is.pao(GEPE)

names(GEPE)
class(GEPE)

GEPE$unitcov
GEPE$survcov

mod1_GEPE<-occMod(model=list(psi~1,p~1),data=GEPE,type="so")
mod2_GEPE<-occMod(model=list(psi~Lat,p~1),data=GEPE,type="so")
mod3_GEPE<-occMod(model=list(psi~Long,p~1),data=GEPE,type="so")
mod4_GEPE<-occMod(model=list(psi~Lat+Long,p~1),data=GEPE,type="so")
mod5_GEPE<-occMod(model=list(psi~Hab,p~1),data=GEPE,type="so")
mod6_GEPE<-occMod(model=list(psi~Hab+Depth,p~1),data=GEPE,type="so")
mod7_GEPE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GEPE,type="so")
mod8_GEPE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GEPE,type="so")
mod9_GEPE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GEPE,type="so")
mod10_GEPE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GEPE,type="so")
mod11_GEPE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GEPE,type="so")
mod12_GEPE<-occMod(model=list(psi~1,p~Effort),data=GEPE,type="so")
mod13_GEPE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GEPE,type="so")
mod14_GEPE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GEPE,type="so")
mod15_GEPE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GEPE,type="so")
mod16_GEPE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GEPE,type="so")
mod17_GEPE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GEPE,type="so")
mod18_GEPE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GEPE,type="so")
mod19_GEPE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GEPE,type="so")
mod20_GEPE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GEPE,type="so")

GEPE_models<-list(mod1_GEPE,mod2_GEPE,mod3_GEPE,mod4_GEPE,mod5_GEPE,mod6_GEPE,mod7_GEPE,mod8_GEPE,mod9_GEPE,mod10_GEPE,mod11_GEPE,mod12_GEPE,mod13_GEPE,mod14_GEPE,mod15_GEPE,mod16_GEPE,mod17_GEPE,mod18_GEPE,mod19_GEPE,mod20_GEPE)
GEPE_results<-createAicTable(GEPE_models)
summary(GEPE_results)
capture.output(GEPE_results,file="nwhi_GEPE.txt")

write.table((GEPE_results[["table"]]),file = "nwhi_GEPE_AICTable.csv",sep = ",")

GEPE.psi.ma<-modAvg(aic.tab=GEPE_results,param="psi",index = 1:nrow(GEPE_results$table),conf = 0.95,predict = F,global_nwhi)
GEPE.p.ma<-modAvg(aic.tab=GEPE_results,param="p",index = 1:nrow(GEPE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GEPE.psi.ma,file="nwhi_GEPE_psi.csv",sep=",")
write.table(GEPE.p.ma,file="nwhi_GEPE_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GOBI")
getwd()

GOBI_count<-read.csv("GOBI_count.csv")

GOBI_count<-data.frame(GOBI_count,row.names = 1)

GOBI<-createPao(data=GOBI_count,unitcov=hab,survcov=obs)

is.pao(GOBI)

names(GOBI)
class(GOBI)

GOBI$unitcov
GOBI$survcov

mod1_GOBI<-occMod(model=list(psi~1,p~1),data=GOBI,type="so")
mod2_GOBI<-occMod(model=list(psi~Lat,p~1),data=GOBI,type="so")
mod3_GOBI<-occMod(model=list(psi~Long,p~1),data=GOBI,type="so")
mod4_GOBI<-occMod(model=list(psi~Lat+Long,p~1),data=GOBI,type="so")
mod5_GOBI<-occMod(model=list(psi~Hab,p~1),data=GOBI,type="so")
mod6_GOBI<-occMod(model=list(psi~Hab+Depth,p~1),data=GOBI,type="so")
mod7_GOBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GOBI,type="so")
mod8_GOBI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GOBI,type="so")
mod9_GOBI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GOBI,type="so")
mod10_GOBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GOBI,type="so")
mod11_GOBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GOBI,type="so")
mod12_GOBI<-occMod(model=list(psi~1,p~Effort),data=GOBI,type="so")
mod13_GOBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GOBI,type="so")
mod14_GOBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GOBI,type="so")
mod15_GOBI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GOBI,type="so")
mod16_GOBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GOBI,type="so")
mod17_GOBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GOBI,type="so")
mod18_GOBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GOBI,type="so")
mod19_GOBI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GOBI,type="so")
mod20_GOBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GOBI,type="so")

GOBI_models<-list(mod1_GOBI,mod2_GOBI,mod3_GOBI,mod4_GOBI,mod5_GOBI,mod6_GOBI,mod7_GOBI,mod8_GOBI,mod9_GOBI,mod10_GOBI,mod11_GOBI,mod12_GOBI,mod13_GOBI,mod14_GOBI,mod15_GOBI,mod16_GOBI,mod17_GOBI,mod18_GOBI,mod19_GOBI,mod20_GOBI)
GOBI_results<-createAicTable(GOBI_models)
summary(GOBI_results)
capture.output(GOBI_results,file="nwhi_GOBI.txt")

write.table((GOBI_results[["table"]]),file = "nwhi_GOBI_AICTable.csv",sep = ",")

GOBI.psi.ma<-modAvg(aic.tab=GOBI_results,param="psi",index = 1:nrow(GOBI_results$table),conf = 0.95,predict = F,global_nwhi)
GOBI.p.ma<-modAvg(aic.tab=GOBI_results,param="p",index = 1:nrow(GOBI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GOBI.psi.ma,file="nwhi_GOBI_psi.csv",sep=",")
write.table(GOBI.p.ma,file="nwhi_GOBI_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GOVA")
getwd()

GOVA_count<-read.csv("GOVA_count.csv")

GOVA_count<-data.frame(GOVA_count,row.names = 1)

GOVA<-createPao(data=GOVA_count,unitcov=hab,survcov=obs)

is.pao(GOVA)

names(GOVA)
class(GOVA)

GOVA$unitcov
GOVA$survcov

mod1_GOVA<-occMod(model=list(psi~1,p~1),data=GOVA,type="so")
mod2_GOVA<-occMod(model=list(psi~Lat,p~1),data=GOVA,type="so")
mod3_GOVA<-occMod(model=list(psi~Long,p~1),data=GOVA,type="so")
mod4_GOVA<-occMod(model=list(psi~Lat+Long,p~1),data=GOVA,type="so")
mod5_GOVA<-occMod(model=list(psi~Hab,p~1),data=GOVA,type="so")
mod6_GOVA<-occMod(model=list(psi~Hab+Depth,p~1),data=GOVA,type="so")
mod7_GOVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GOVA,type="so")
mod8_GOVA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GOVA,type="so")
mod9_GOVA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GOVA,type="so")
mod10_GOVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GOVA,type="so")
mod11_GOVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GOVA,type="so")
mod12_GOVA<-occMod(model=list(psi~1,p~Effort),data=GOVA,type="so")
mod13_GOVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GOVA,type="so")
mod14_GOVA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GOVA,type="so")
mod15_GOVA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GOVA,type="so")
mod16_GOVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GOVA,type="so")
mod17_GOVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GOVA,type="so")
mod18_GOVA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GOVA,type="so")
mod19_GOVA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GOVA,type="so")
mod20_GOVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GOVA,type="so")

GOVA_models<-list(mod1_GOVA,mod2_GOVA,mod3_GOVA,mod4_GOVA,mod5_GOVA,mod6_GOVA,mod7_GOVA,mod8_GOVA,mod9_GOVA,mod10_GOVA,mod11_GOVA,mod12_GOVA,mod13_GOVA,mod14_GOVA,mod15_GOVA,mod16_GOVA,mod17_GOVA,mod18_GOVA,mod19_GOVA,mod20_GOVA)
GOVA_results<-createAicTable(GOVA_models)
summary(GOVA_results)
capture.output(GOVA_results,file="nwhi_GOVA.txt")

write.table((GOVA_results[["table"]]),file = "nwhi_GOVA_AICTable.csv",sep = ",")

GOVA.psi.ma<-modAvg(aic.tab=GOVA_results,param="psi",index = 1:nrow(GOVA_results$table),conf = 0.95,predict = F,global_nwhi)
GOVA.p.ma<-modAvg(aic.tab=GOVA_results,param="p",index = 1:nrow(GOVA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GOVA.psi.ma,file="nwhi_GOVA_psi.csv",sep=",")
write.table(GOVA.p.ma,file="nwhi_GOVA_p.csv",sep=",")

###################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GOVI")
getwd()

GOVI_count<-read.csv("GOVI_count.csv")

GOVI_count<-data.frame(GOVI_count,row.names = 1)

GOVI<-createPao(data=GOVI_count,unitcov=hab,survcov=obs)

is.pao(GOVI)

names(GOVI)
class(GOVI)

GOVI$unitcov
GOVI$survcov

mod1_GOVI<-occMod(model=list(psi~1,p~1),data=GOVI,type="so")
mod2_GOVI<-occMod(model=list(psi~Lat,p~1),data=GOVI,type="so")
mod3_GOVI<-occMod(model=list(psi~Long,p~1),data=GOVI,type="so")
mod4_GOVI<-occMod(model=list(psi~Lat+Long,p~1),data=GOVI,type="so")
mod5_GOVI<-occMod(model=list(psi~Hab,p~1),data=GOVI,type="so")
mod6_GOVI<-occMod(model=list(psi~Hab+Depth,p~1),data=GOVI,type="so")
mod7_GOVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GOVI,type="so")
mod8_GOVI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GOVI,type="so")
mod9_GOVI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GOVI,type="so")
mod10_GOVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GOVI,type="so")
mod11_GOVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GOVI,type="so")
mod12_GOVI<-occMod(model=list(psi~1,p~Effort),data=GOVI,type="so")
mod13_GOVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GOVI,type="so")
mod14_GOVI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GOVI,type="so")
mod15_GOVI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GOVI,type="so")
mod16_GOVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GOVI,type="so")
mod17_GOVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GOVI,type="so")
mod18_GOVI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GOVI,type="so")
mod19_GOVI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GOVI,type="so")
mod20_GOVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GOVI,type="so")

GOVI_models<-list(mod1_GOVI,mod2_GOVI,mod3_GOVI,mod4_GOVI,mod5_GOVI,mod6_GOVI,mod7_GOVI,mod8_GOVI,mod9_GOVI,mod10_GOVI,mod11_GOVI,mod12_GOVI,mod13_GOVI,mod14_GOVI,mod15_GOVI,mod16_GOVI,mod17_GOVI,mod18_GOVI,mod19_GOVI,mod20_GOVI)
GOVI_results<-createAicTable(GOVI_models)
summary(GOVI_results)
capture.output(GOVI_results,file="nwhi_GOVI.txt")

write.table((GOVI_results[["table"]]),file = "nwhi_GOVI_AICTable.csv",sep = ",")

GOVI.psi.ma<-modAvg(aic.tab=GOVI_results,param="psi",index = 1:nrow(GOVI_results$table),conf = 0.95,predict = F,global_nwhi)
GOVI.p.ma<-modAvg(aic.tab=GOVI_results,param="p",index = 1:nrow(GOVI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GOVI.psi.ma,file="nwhi_GOVI_psi.csv",sep=",")
write.table(GOVI.p.ma,file="nwhi_GOVI_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GUCU")
getwd()

GUCU_count<-read.csv("GUCU_count.csv")

GUCU_count<-data.frame(GUCU_count,row.names = 1)

GUCU<-createPao(data=GUCU_count,unitcov=hab,survcov=obs)

is.pao(GUCU)

names(GUCU)
class(GUCU)

GUCU$unitcov
GUCU$survcov

mod1_GUCU<-occMod(model=list(psi~1,p~1),data=GUCU,type="so")
mod2_GUCU<-occMod(model=list(psi~Lat,p~1),data=GUCU,type="so")
mod3_GUCU<-occMod(model=list(psi~Long,p~1),data=GUCU,type="so")
mod4_GUCU<-occMod(model=list(psi~Lat+Long,p~1),data=GUCU,type="so")
mod5_GUCU<-occMod(model=list(psi~Hab,p~1),data=GUCU,type="so")
mod6_GUCU<-occMod(model=list(psi~Hab+Depth,p~1),data=GUCU,type="so")
mod7_GUCU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GUCU,type="so")
mod8_GUCU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GUCU,type="so")
mod9_GUCU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GUCU,type="so")
mod10_GUCU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GUCU,type="so")
mod11_GUCU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GUCU,type="so")
mod12_GUCU<-occMod(model=list(psi~1,p~Effort),data=GUCU,type="so")
mod13_GUCU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GUCU,type="so")
mod14_GUCU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GUCU,type="so")
mod15_GUCU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GUCU,type="so")
mod16_GUCU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GUCU,type="so")
mod17_GUCU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GUCU,type="so")
mod18_GUCU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GUCU,type="so")
mod19_GUCU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GUCU,type="so")
mod20_GUCU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GUCU,type="so")

GUCU_models<-list(mod1_GUCU,mod2_GUCU,mod3_GUCU,mod4_GUCU,mod5_GUCU,mod6_GUCU,mod7_GUCU,mod8_GUCU,mod9_GUCU,mod10_GUCU,mod11_GUCU,mod12_GUCU,mod13_GUCU,mod14_GUCU,mod15_GUCU,mod16_GUCU,mod17_GUCU,mod18_GUCU,mod19_GUCU,mod20_GUCU)
GUCU_results<-createAicTable(GUCU_models)
summary(GUCU_results)
capture.output(GUCU_results,file="nwhi_GUCU.txt")

write.table((GUCU_results[["table"]]),file = "nwhi_GUCU_AICTable.csv",sep = ",")

GUCU.psi.ma<-modAvg(aic.tab=GUCU_results,param="psi",index = 1:nrow(GUCU_results$table),conf = 0.95,predict = F,global_nwhi)
GUCU.p.ma<-modAvg(aic.tab=GUCU_results,param="p",index = 1:nrow(GUCU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GUCU.psi.ma,file="nwhi_GUCU_psi.csv",sep=",")
write.table(GUCU.p.ma,file="nwhi_GUCU_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GYEU")
getwd()

GYEU_count<-read.csv("GYEU_count.csv")

GYEU_count<-data.frame(GYEU_count,row.names = 1)

GYEU<-createPao(data=GYEU_count,unitcov=hab,survcov=obs)

is.pao(GYEU)

names(GYEU)
class(GYEU)

GYEU$unitcov
GYEU$survcov

mod1_GYEU<-occMod(model=list(psi~1,p~1),data=GYEU,type="so")
mod2_GYEU<-occMod(model=list(psi~Lat,p~1),data=GYEU,type="so")
mod3_GYEU<-occMod(model=list(psi~Long,p~1),data=GYEU,type="so")
mod4_GYEU<-occMod(model=list(psi~Lat+Long,p~1),data=GYEU,type="so")
mod5_GYEU<-occMod(model=list(psi~Hab,p~1),data=GYEU,type="so")
mod6_GYEU<-occMod(model=list(psi~Hab+Depth,p~1),data=GYEU,type="so")
mod7_GYEU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GYEU,type="so")
mod8_GYEU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GYEU,type="so")
mod9_GYEU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GYEU,type="so")
mod10_GYEU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYEU,type="so")
mod11_GYEU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYEU,type="so")
mod12_GYEU<-occMod(model=list(psi~1,p~Effort),data=GYEU,type="so")
mod13_GYEU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYEU,type="so")
mod14_GYEU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GYEU,type="so")
mod15_GYEU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GYEU,type="so")
mod16_GYEU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYEU,type="so")
mod17_GYEU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GYEU,type="so")
mod18_GYEU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYEU,type="so")
mod19_GYEU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYEU,type="so")
mod20_GYEU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GYEU,type="so")

GYEU_models<-list(mod1_GYEU,mod2_GYEU,mod3_GYEU,mod4_GYEU,mod5_GYEU,mod6_GYEU,mod7_GYEU,mod8_GYEU,mod9_GYEU,mod10_GYEU,mod11_GYEU,mod12_GYEU,mod13_GYEU,mod14_GYEU,mod15_GYEU,mod16_GYEU,mod17_GYEU,mod18_GYEU,mod19_GYEU,mod20_GYEU)
GYEU_results<-createAicTable(GYEU_models)
summary(GYEU_results)
capture.output(GYEU_results,file="nwhi_GYEU.txt")

write.table((GYEU_results[["table"]]),file = "nwhi_GYEU_AICTable.csv",sep = ",")

GYEU.psi.ma<-modAvg(aic.tab=GYEU_results,param="psi",index = 1:nrow(GYEU_results$table),conf = 0.95,predict = F,global_nwhi)
GYEU.p.ma<-modAvg(aic.tab=GYEU_results,param="p",index = 1:nrow(GYEU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GYEU.psi.ma,file="nwhi_GYEU_psi.csv",sep=",")
write.table(GYEU.p.ma,file="nwhi_GYEU_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GYFL")
getwd()

GYFL_count<-read.csv("GYFL_count.csv")

GYFL_count<-data.frame(GYFL_count,row.names = 1)

GYFL<-createPao(data=GYFL_count,unitcov=hab,survcov=obs)

is.pao(GYFL)

names(GYFL)
class(GYFL)

GYFL$unitcov
GYFL$survcov

mod1_GYFL<-occMod(model=list(psi~1,p~1),data=GYFL,type="so")
mod2_GYFL<-occMod(model=list(psi~Lat,p~1),data=GYFL,type="so")
mod3_GYFL<-occMod(model=list(psi~Long,p~1),data=GYFL,type="so")
mod4_GYFL<-occMod(model=list(psi~Lat+Long,p~1),data=GYFL,type="so")
mod5_GYFL<-occMod(model=list(psi~Hab,p~1),data=GYFL,type="so")
mod6_GYFL<-occMod(model=list(psi~Hab+Depth,p~1),data=GYFL,type="so")
mod7_GYFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GYFL,type="so")
mod8_GYFL<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GYFL,type="so")
mod9_GYFL<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GYFL,type="so")
mod10_GYFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYFL,type="so")
mod11_GYFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYFL,type="so")
mod12_GYFL<-occMod(model=list(psi~1,p~Effort),data=GYFL,type="so")
mod13_GYFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYFL,type="so")
mod14_GYFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GYFL,type="so")
mod15_GYFL<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GYFL,type="so")
mod16_GYFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYFL,type="so")
mod17_GYFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GYFL,type="so")
mod18_GYFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYFL,type="so")
mod19_GYFL<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYFL,type="so")
mod20_GYFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GYFL,type="so")

GYFL_models<-list(mod1_GYFL,mod2_GYFL,mod3_GYFL,mod4_GYFL,mod5_GYFL,mod6_GYFL,mod7_GYFL,mod8_GYFL,mod9_GYFL,mod10_GYFL,mod11_GYFL,mod12_GYFL,mod13_GYFL,mod14_GYFL,mod15_GYFL,mod16_GYFL,mod17_GYFL,mod18_GYFL,mod19_GYFL,mod20_GYFL)
GYFL_results<-createAicTable(GYFL_models)
summary(GYFL_results)
capture.output(GYFL_results,file="nwhi_GYFL.txt")

write.table((GYFL_results[["table"]]),file = "nwhi_GYFL_AICTable.csv",sep = ",")

GYFL.psi.ma<-modAvg(aic.tab=GYFL_results,param="psi",index = 1:nrow(GYFL_results$table),conf = 0.95,predict = F,global_nwhi)
GYFL.p.ma<-modAvg(aic.tab=GYFL_results,param="p",index = 1:nrow(GYFL_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GYFL.psi.ma,file="nwhi_GYFL_psi.csv",sep=",")
write.table(GYFL.p.ma,file="nwhi_GYFL_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GYJA")
getwd()

GYJA_count<-read.csv("GYJA_count.csv")

GYJA_count<-data.frame(GYJA_count,row.names = 1)

GYJA<-createPao(data=GYJA_count,unitcov=hab,survcov=obs)

is.pao(GYJA)

names(GYJA)
class(GYJA)

GYJA$unitcov
GYJA$survcov

mod1_GYJA<-occMod(model=list(psi~1,p~1),data=GYJA,type="so")
mod2_GYJA<-occMod(model=list(psi~Lat,p~1),data=GYJA,type="so")
mod3_GYJA<-occMod(model=list(psi~Long,p~1),data=GYJA,type="so")
mod4_GYJA<-occMod(model=list(psi~Lat+Long,p~1),data=GYJA,type="so")
mod5_GYJA<-occMod(model=list(psi~Hab,p~1),data=GYJA,type="so")
mod6_GYJA<-occMod(model=list(psi~Hab+Depth,p~1),data=GYJA,type="so")
mod7_GYJA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GYJA,type="so")
mod8_GYJA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GYJA,type="so")
mod9_GYJA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GYJA,type="so")
mod10_GYJA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYJA,type="so")
mod11_GYJA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYJA,type="so")
mod12_GYJA<-occMod(model=list(psi~1,p~Effort),data=GYJA,type="so")
mod13_GYJA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYJA,type="so")
mod14_GYJA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GYJA,type="so")
mod15_GYJA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GYJA,type="so")
mod16_GYJA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYJA,type="so")
mod17_GYJA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GYJA,type="so")
mod18_GYJA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYJA,type="so")
mod19_GYJA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYJA,type="so")
mod20_GYJA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GYJA,type="so")

GYJA_models<-list(mod1_GYJA,mod2_GYJA,mod3_GYJA,mod4_GYJA,mod5_GYJA,mod6_GYJA,mod7_GYJA,mod8_GYJA,mod9_GYJA,mod10_GYJA,mod11_GYJA,mod12_GYJA,mod13_GYJA,mod14_GYJA,mod15_GYJA,mod16_GYJA,mod17_GYJA,mod18_GYJA,mod19_GYJA,mod20_GYJA)
GYJA_results<-createAicTable(GYJA_models)
summary(GYJA_results)
capture.output(GYJA_results,file="nwhi_GYJA.txt")

write.table((GYJA_results[["table"]]),file = "nwhi_GYJA_AICTable.csv",sep = ",")

GYJA.psi.ma<-modAvg(aic.tab=GYJA_results,param="psi",index = 1:nrow(GYJA_results$table),conf = 0.95,predict = F,global_nwhi)
GYJA.p.ma<-modAvg(aic.tab=GYJA_results,param="p",index = 1:nrow(GYJA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GYJA.psi.ma,file="nwhi_GYJA_psi.csv",sep=",")
write.table(GYJA.p.ma,file="nwhi_GYJA_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GYME")
getwd()

GYME_count<-read.csv("GYME_count.csv")

GYME_count<-data.frame(GYME_count,row.names = 1)

GYME<-createPao(data=GYME_count,unitcov=hab,survcov=obs)

is.pao(GYME)

names(GYME)
class(GYME)

GYME$unitcov
GYME$survcov

mod1_GYME<-occMod(model=list(psi~1,p~1),data=GYME,type="so")
mod2_GYME<-occMod(model=list(psi~Lat,p~1),data=GYME,type="so")
mod3_GYME<-occMod(model=list(psi~Long,p~1),data=GYME,type="so")
mod4_GYME<-occMod(model=list(psi~Lat+Long,p~1),data=GYME,type="so")
mod5_GYME<-occMod(model=list(psi~Hab,p~1),data=GYME,type="so")
mod6_GYME<-occMod(model=list(psi~Hab+Depth,p~1),data=GYME,type="so")
mod7_GYME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GYME,type="so")
mod8_GYME<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GYME,type="so")
mod9_GYME<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GYME,type="so")
mod10_GYME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYME,type="so")
mod11_GYME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYME,type="so")
mod12_GYME<-occMod(model=list(psi~1,p~Effort),data=GYME,type="so")
mod13_GYME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYME,type="so")
mod14_GYME<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GYME,type="so")
mod15_GYME<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GYME,type="so")
mod16_GYME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYME,type="so")
mod17_GYME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GYME,type="so")
mod18_GYME<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYME,type="so")
mod19_GYME<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYME,type="so")
mod20_GYME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GYME,type="so")

GYME_models<-list(mod1_GYME,mod2_GYME,mod3_GYME,mod4_GYME,mod5_GYME,mod6_GYME,mod7_GYME,mod8_GYME,mod9_GYME,mod10_GYME,mod11_GYME,mod12_GYME,mod13_GYME,mod14_GYME,mod15_GYME,mod16_GYME,mod17_GYME,mod18_GYME,mod19_GYME,mod20_GYME)
GYME_results<-createAicTable(GYME_models)
summary(GYME_results)
capture.output(GYME_results,file="nwhi_GYME.txt")

write.table((GYME_results[["table"]]),file = "nwhi_GYME_AICTable.csv",sep = ",")

GYME.psi.ma<-modAvg(aic.tab=GYME_results,param="psi",index = 1:nrow(GYME_results$table),conf = 0.95,predict = F,global_nwhi)
GYME.p.ma<-modAvg(aic.tab=GYME_results,param="p",index = 1:nrow(GYME_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GYME.psi.ma,file="nwhi_GYME_psi.csv",sep=",")
write.table(GYME.p.ma,file="nwhi_GYME_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GYSP")
getwd()

GYSP_count<-read.csv("GYSP_count.csv")

GYSP_count<-data.frame(GYSP_count,row.names = 1)

GYSP<-createPao(data=GYSP_count,unitcov=hab,survcov=obs)

is.pao(GYSP)

names(GYSP)
class(GYSP)

GYSP$unitcov
GYSP$survcov

mod1_GYSP<-occMod(model=list(psi~1,p~1),data=GYSP,type="so")
mod2_GYSP<-occMod(model=list(psi~Lat,p~1),data=GYSP,type="so")
mod3_GYSP<-occMod(model=list(psi~Long,p~1),data=GYSP,type="so")
mod4_GYSP<-occMod(model=list(psi~Lat+Long,p~1),data=GYSP,type="so")
mod5_GYSP<-occMod(model=list(psi~Hab,p~1),data=GYSP,type="so")
mod6_GYSP<-occMod(model=list(psi~Hab+Depth,p~1),data=GYSP,type="so")
mod7_GYSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GYSP,type="so")
mod8_GYSP<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GYSP,type="so")
mod9_GYSP<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GYSP,type="so")
mod10_GYSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYSP,type="so")
mod11_GYSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYSP,type="so")
mod12_GYSP<-occMod(model=list(psi~1,p~Effort),data=GYSP,type="so")
mod13_GYSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYSP,type="so")
mod14_GYSP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GYSP,type="so")
mod15_GYSP<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GYSP,type="so")
mod16_GYSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYSP,type="so")
mod17_GYSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GYSP,type="so")
mod18_GYSP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYSP,type="so")
mod19_GYSP<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYSP,type="so")
mod20_GYSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GYSP,type="so")

GYSP_models<-list(mod1_GYSP,mod2_GYSP,mod3_GYSP,mod4_GYSP,mod5_GYSP,mod6_GYSP,mod7_GYSP,mod8_GYSP,mod9_GYSP,mod10_GYSP,mod11_GYSP,mod12_GYSP,mod13_GYSP,mod14_GYSP,mod15_GYSP,mod16_GYSP,mod17_GYSP,mod18_GYSP,mod19_GYSP,mod20_GYSP)
GYSP_results<-createAicTable(GYSP_models)
summary(GYSP_results)
capture.output(GYSP_results,file="nwhi_GYSP.txt")

write.table((GYSP_results[["table"]]),file = "nwhi_GYSP_AICTable.csv",sep = ",")

GYSP.psi.ma<-modAvg(aic.tab=GYSP_results,param="psi",index = 1:nrow(GYSP_results$table),conf = 0.95,predict = F,global_nwhi)
GYSP.p.ma<-modAvg(aic.tab=GYSP_results,param="p",index = 1:nrow(GYSP_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GYSP.psi.ma,file="nwhi_GYSP_psi.csv",sep=",")
write.table(GYSP.p.ma,file="nwhi_GYSP_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/GYUN")
getwd()

GYUN_count<-read.csv("GYUN_count.csv")

GYUN_count<-data.frame(GYUN_count,row.names = 1)

GYUN<-createPao(data=GYUN_count,unitcov=hab,survcov=obs)

is.pao(GYUN)

names(GYUN)
class(GYUN)

GYUN$unitcov
GYUN$survcov

mod1_GYUN<-occMod(model=list(psi~1,p~1),data=GYUN,type="so")
mod2_GYUN<-occMod(model=list(psi~Lat,p~1),data=GYUN,type="so")
mod3_GYUN<-occMod(model=list(psi~Long,p~1),data=GYUN,type="so")
mod4_GYUN<-occMod(model=list(psi~Lat+Long,p~1),data=GYUN,type="so")
mod5_GYUN<-occMod(model=list(psi~Hab,p~1),data=GYUN,type="so")
mod6_GYUN<-occMod(model=list(psi~Hab+Depth,p~1),data=GYUN,type="so")
mod7_GYUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=GYUN,type="so")
mod8_GYUN<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=GYUN,type="so")
mod9_GYUN<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=GYUN,type="so")
mod10_GYUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYUN,type="so")
mod11_GYUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYUN,type="so")
mod12_GYUN<-occMod(model=list(psi~1,p~Effort),data=GYUN,type="so")
mod13_GYUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYUN,type="so")
mod14_GYUN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=GYUN,type="so")
mod15_GYUN<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=GYUN,type="so")
mod16_GYUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=GYUN,type="so")
mod17_GYUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=GYUN,type="so")
mod18_GYUN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=GYUN,type="so")
mod19_GYUN<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=GYUN,type="so")
mod20_GYUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=GYUN,type="so")

GYUN_models<-list(mod1_GYUN,mod2_GYUN,mod3_GYUN,mod4_GYUN,mod5_GYUN,mod6_GYUN,mod7_GYUN,mod8_GYUN,mod9_GYUN,mod10_GYUN,mod11_GYUN,mod12_GYUN,mod13_GYUN,mod14_GYUN,mod15_GYUN,mod16_GYUN,mod17_GYUN,mod18_GYUN,mod19_GYUN,mod20_GYUN)
GYUN_results<-createAicTable(GYUN_models)
summary(GYUN_results)
capture.output(GYUN_results,file="nwhi_GYUN.txt")

write.table((GYUN_results[["table"]]),file = "nwhi_GYUN_AICTable.csv",sep = ",")

GYUN.psi.ma<-modAvg(aic.tab=GYUN_results,param="psi",index = 1:nrow(GYUN_results$table),conf = 0.95,predict = F,global_nwhi)
GYUN.p.ma<-modAvg(aic.tab=GYUN_results,param="p",index = 1:nrow(GYUN_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(GYUN.psi.ma,file="nwhi_GYUN_psi.csv",sep=",")
write.table(GYUN.p.ma,file="nwhi_GYUN_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/HAOR")
getwd()

HAOR_count<-read.csv("HAOR_count.csv")

HAOR_count<-data.frame(HAOR_count,row.names = 1)

HAOR<-createPao(data=HAOR_count,unitcov=hab,survcov=obs)

is.pao(HAOR)

names(HAOR)
class(HAOR)

HAOR$unitcov
HAOR$survcov

mod1_HAOR<-occMod(model=list(psi~1,p~1),data=HAOR,type="so")
mod2_HAOR<-occMod(model=list(psi~Lat,p~1),data=HAOR,type="so")
mod3_HAOR<-occMod(model=list(psi~Long,p~1),data=HAOR,type="so")
mod4_HAOR<-occMod(model=list(psi~Lat+Long,p~1),data=HAOR,type="so")
mod5_HAOR<-occMod(model=list(psi~Hab,p~1),data=HAOR,type="so")
mod6_HAOR<-occMod(model=list(psi~Hab+Depth,p~1),data=HAOR,type="so")
mod7_HAOR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=HAOR,type="so")
mod8_HAOR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=HAOR,type="so")
mod9_HAOR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=HAOR,type="so")
mod10_HAOR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HAOR,type="so")
mod11_HAOR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HAOR,type="so")
mod12_HAOR<-occMod(model=list(psi~1,p~Effort),data=HAOR,type="so")
mod13_HAOR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HAOR,type="so")
mod14_HAOR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=HAOR,type="so")
mod15_HAOR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=HAOR,type="so")
mod16_HAOR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HAOR,type="so")
mod17_HAOR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=HAOR,type="so")
mod18_HAOR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HAOR,type="so")
mod19_HAOR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HAOR,type="so")
mod20_HAOR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=HAOR,type="so")

HAOR_models<-list(mod1_HAOR,mod2_HAOR,mod3_HAOR,mod4_HAOR,mod5_HAOR,mod6_HAOR,mod7_HAOR,mod8_HAOR,mod9_HAOR,mod10_HAOR,mod11_HAOR,mod12_HAOR,mod13_HAOR,mod14_HAOR,mod15_HAOR,mod16_HAOR,mod17_HAOR,mod18_HAOR,mod19_HAOR,mod20_HAOR)
HAOR_results<-createAicTable(HAOR_models)
summary(HAOR_results)
capture.output(HAOR_results,file="nwhi_HAOR.txt")

write.table((HAOR_results[["table"]]),file = "nwhi_HAOR_AICTable.csv",sep = ",")

HAOR.psi.ma<-modAvg(aic.tab=HAOR_results,param="psi",index = 1:nrow(HAOR_results$table),conf = 0.95,predict = F,global_nwhi)
HAOR.p.ma<-modAvg(aic.tab=HAOR_results,param="p",index = 1:nrow(HAOR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(HAOR.psi.ma,file="nwhi_HAOR_psi.csv",sep=",")
write.table(HAOR.p.ma,file="nwhi_HAOR_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/HECR")
getwd()

HECR_count<-read.csv("HECR_count.csv")

HECR_count<-data.frame(HECR_count,row.names = 1)

HECR<-createPao(data=HECR_count,unitcov=hab,survcov=obs)

is.pao(HECR)

names(HECR)
class(HECR)

HECR$unitcov
HECR$survcov

mod1_HECR<-occMod(model=list(psi~1,p~1),data=HECR,type="so")
mod2_HECR<-occMod(model=list(psi~Lat,p~1),data=HECR,type="so")
mod3_HECR<-occMod(model=list(psi~Long,p~1),data=HECR,type="so")
mod4_HECR<-occMod(model=list(psi~Lat+Long,p~1),data=HECR,type="so")
mod5_HECR<-occMod(model=list(psi~Hab,p~1),data=HECR,type="so")
mod6_HECR<-occMod(model=list(psi~Hab+Depth,p~1),data=HECR,type="so")
mod7_HECR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=HECR,type="so")
mod8_HECR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=HECR,type="so")
mod9_HECR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=HECR,type="so")
mod10_HECR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HECR,type="so")
mod11_HECR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HECR,type="so")
mod12_HECR<-occMod(model=list(psi~1,p~Effort),data=HECR,type="so")
mod13_HECR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HECR,type="so")
mod14_HECR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=HECR,type="so")
mod15_HECR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=HECR,type="so")
mod16_HECR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HECR,type="so")
mod17_HECR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=HECR,type="so")
mod18_HECR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HECR,type="so")
mod19_HECR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HECR,type="so")
mod20_HECR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=HECR,type="so")

HECR_models<-list(mod1_HECR,mod2_HECR,mod3_HECR,mod4_HECR,mod5_HECR,mod6_HECR,mod7_HECR,mod8_HECR,mod9_HECR,mod10_HECR,mod11_HECR,mod12_HECR,mod13_HECR,mod14_HECR,mod15_HECR,mod16_HECR,mod17_HECR,mod18_HECR,mod19_HECR,mod20_HECR)
HECR_results<-createAicTable(HECR_models)
summary(HECR_results)
capture.output(HECR_results,file="nwhi_HECR.txt")

write.table((HECR_results[["table"]]),file = "nwhi_HECR_AICTable.csv",sep = ",")

HECR.psi.ma<-modAvg(aic.tab=HECR_results,param="psi",index = 1:nrow(HECR_results$table),conf = 0.95,predict = F,global_nwhi)
HECR.p.ma<-modAvg(aic.tab=HECR_results,param="p",index = 1:nrow(HECR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(HECR.psi.ma,file="nwhi_HECR_psi.csv",sep=",")
write.table(HECR.p.ma,file="nwhi_HECR_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/HEDI")
getwd()

HEDI_count<-read.csv("HEDI_count.csv")

HEDI_count<-data.frame(HEDI_count,row.names = 1)

HEDI<-createPao(data=HEDI_count,unitcov=hab,survcov=obs)

is.pao(HEDI)

names(HEDI)
class(HEDI)

HEDI$unitcov
HEDI$survcov

mod1_HEDI<-occMod(model=list(psi~1,p~1),data=HEDI,type="so")
mod2_HEDI<-occMod(model=list(psi~Lat,p~1),data=HEDI,type="so")
mod3_HEDI<-occMod(model=list(psi~Long,p~1),data=HEDI,type="so")
mod4_HEDI<-occMod(model=list(psi~Lat+Long,p~1),data=HEDI,type="so")
mod5_HEDI<-occMod(model=list(psi~Hab,p~1),data=HEDI,type="so")
mod6_HEDI<-occMod(model=list(psi~Hab+Depth,p~1),data=HEDI,type="so")
mod7_HEDI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=HEDI,type="so")
mod8_HEDI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=HEDI,type="so")
mod9_HEDI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=HEDI,type="so")
mod10_HEDI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HEDI,type="so")
mod11_HEDI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HEDI,type="so")
mod12_HEDI<-occMod(model=list(psi~1,p~Effort),data=HEDI,type="so")
mod13_HEDI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HEDI,type="so")
mod14_HEDI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=HEDI,type="so")
mod15_HEDI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=HEDI,type="so")
mod16_HEDI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HEDI,type="so")
mod17_HEDI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=HEDI,type="so")
mod18_HEDI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HEDI,type="so")
mod19_HEDI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HEDI,type="so")
mod20_HEDI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=HEDI,type="so")

HEDI_models<-list(mod1_HEDI,mod2_HEDI,mod3_HEDI,mod4_HEDI,mod5_HEDI,mod6_HEDI,mod7_HEDI,mod8_HEDI,mod9_HEDI,mod10_HEDI,mod11_HEDI,mod12_HEDI,mod13_HEDI,mod14_HEDI,mod15_HEDI,mod16_HEDI,mod17_HEDI,mod18_HEDI,mod19_HEDI,mod20_HEDI)
HEDI_results<-createAicTable(HEDI_models)
summary(HEDI_results)
capture.output(HEDI_results,file="nwhi_HEDI.txt")

write.table((HEDI_results[["table"]]),file = "nwhi_HEDI_AICTable.csv",sep = ",")

HEDI.psi.ma<-modAvg(aic.tab=HEDI_results,param="psi",index = 1:nrow(HEDI_results$table),conf = 0.95,predict = F,global_nwhi)
HEDI.p.ma<-modAvg(aic.tab=HEDI_results,param="p",index = 1:nrow(HEDI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(HEDI.psi.ma,file="nwhi_HEDI_psi.csv",sep=",")
write.table(HEDI.p.ma,file="nwhi_HEDI_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/HEPO")
getwd()

HEPO_count<-read.csv("HEPO_count.csv")

HEPO_count<-data.frame(HEPO_count,row.names = 1)

HEPO<-createPao(data=HEPO_count,unitcov=hab,survcov=obs)

is.pao(HEPO)

names(HEPO)
class(HEPO)

HEPO$unitcov
HEPO$survcov

mod1_HEPO<-occMod(model=list(psi~1,p~1),data=HEPO,type="so")
mod2_HEPO<-occMod(model=list(psi~Lat,p~1),data=HEPO,type="so")
mod3_HEPO<-occMod(model=list(psi~Long,p~1),data=HEPO,type="so")
mod4_HEPO<-occMod(model=list(psi~Lat+Long,p~1),data=HEPO,type="so")
mod5_HEPO<-occMod(model=list(psi~Hab,p~1),data=HEPO,type="so")
mod6_HEPO<-occMod(model=list(psi~Hab+Depth,p~1),data=HEPO,type="so")
mod7_HEPO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=HEPO,type="so")
mod8_HEPO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=HEPO,type="so")
mod9_HEPO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=HEPO,type="so")
mod10_HEPO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HEPO,type="so")
mod11_HEPO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HEPO,type="so")
mod12_HEPO<-occMod(model=list(psi~1,p~Effort),data=HEPO,type="so")
mod13_HEPO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HEPO,type="so")
mod14_HEPO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=HEPO,type="so")
mod15_HEPO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=HEPO,type="so")
mod16_HEPO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HEPO,type="so")
mod17_HEPO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=HEPO,type="so")
mod18_HEPO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HEPO,type="so")
mod19_HEPO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HEPO,type="so")
mod20_HEPO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=HEPO,type="so")

HEPO_models<-list(mod1_HEPO,mod2_HEPO,mod3_HEPO,mod4_HEPO,mod5_HEPO,mod6_HEPO,mod7_HEPO,mod8_HEPO,mod9_HEPO,mod10_HEPO,mod11_HEPO,mod12_HEPO,mod13_HEPO,mod14_HEPO,mod15_HEPO,mod16_HEPO,mod17_HEPO,mod18_HEPO,mod19_HEPO,mod20_HEPO)
HEPO_results<-createAicTable(HEPO_models)
summary(HEPO_results)
capture.output(HEPO_results,file="nwhi_HEPO.txt")

write.table((HEPO_results[["table"]]),file = "nwhi_HEPO_AICTable.csv",sep = ",")

HEPO.psi.ma<-modAvg(aic.tab=HEPO_results,param="psi",index = 1:nrow(HEPO_results$table),conf = 0.95,predict = F,global_nwhi)
HEPO.p.ma<-modAvg(aic.tab=HEPO_results,param="p",index = 1:nrow(HEPO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(HEPO.psi.ma,file="nwhi_HEPO_psi.csv",sep=",")
write.table(HEPO.p.ma,file="nwhi_HEPO_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/HETH")
getwd()

HETH_count<-read.csv("HETH_count.csv")

HETH_count<-data.frame(HETH_count,row.names = 1)

HETH<-createPao(data=HETH_count,unitcov=hab,survcov=obs)

is.pao(HETH)

names(HETH)
class(HETH)

HETH$unitcov
HETH$survcov

mod1_HETH<-occMod(model=list(psi~1,p~1),data=HETH,type="so")
mod2_HETH<-occMod(model=list(psi~Lat,p~1),data=HETH,type="so")
mod3_HETH<-occMod(model=list(psi~Long,p~1),data=HETH,type="so")
mod4_HETH<-occMod(model=list(psi~Lat+Long,p~1),data=HETH,type="so")
mod5_HETH<-occMod(model=list(psi~Hab,p~1),data=HETH,type="so")
mod6_HETH<-occMod(model=list(psi~Hab+Depth,p~1),data=HETH,type="so")
mod7_HETH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=HETH,type="so")
mod8_HETH<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=HETH,type="so")
mod9_HETH<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=HETH,type="so")
mod10_HETH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HETH,type="so")
mod11_HETH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HETH,type="so")
mod12_HETH<-occMod(model=list(psi~1,p~Effort),data=HETH,type="so")
mod13_HETH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HETH,type="so")
mod14_HETH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=HETH,type="so")
mod15_HETH<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=HETH,type="so")
mod16_HETH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=HETH,type="so")
mod17_HETH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=HETH,type="so")
mod18_HETH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=HETH,type="so")
mod19_HETH<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=HETH,type="so")
mod20_HETH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=HETH,type="so")

HETH_models<-list(mod1_HETH,mod2_HETH,mod3_HETH,mod4_HETH,mod5_HETH,mod6_HETH,mod7_HETH,mod8_HETH,mod9_HETH,mod10_HETH,mod11_HETH,mod12_HETH,mod13_HETH,mod14_HETH,mod15_HETH,mod16_HETH,mod17_HETH,mod18_HETH,mod19_HETH,mod20_HETH)
HETH_results<-createAicTable(HETH_models)
summary(HETH_results)
capture.output(HETH_results,file="nwhi_HETH.txt")

write.table((HETH_results[["table"]]),file = "nwhi_HETH_AICTable.csv",sep = ",")

HETH.psi.ma<-modAvg(aic.tab=HETH_results,param="psi",index = 1:nrow(HETH_results$table),conf = 0.95,predict = F,global_nwhi)
HETH.p.ma<-modAvg(aic.tab=HETH_results,param="p",index = 1:nrow(HETH_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(HETH.psi.ma,file="nwhi_HETH_psi.csv",sep=",")
write.table(HETH.p.ma,file="nwhi_HETH_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/KAPE")
getwd()

KAPE_count<-read.csv("KAPE_count.csv")

KAPE_count<-data.frame(KAPE_count,row.names = 1)

KAPE<-createPao(data=KAPE_count,unitcov=hab,survcov=obs)

is.pao(KAPE)

names(KAPE)
class(KAPE)

KAPE$unitcov
KAPE$survcov

mod1_KAPE<-occMod(model=list(psi~1,p~1),data=KAPE,type="so")
mod2_KAPE<-occMod(model=list(psi~Lat,p~1),data=KAPE,type="so")
mod3_KAPE<-occMod(model=list(psi~Long,p~1),data=KAPE,type="so")
mod4_KAPE<-occMod(model=list(psi~Lat+Long,p~1),data=KAPE,type="so")
mod5_KAPE<-occMod(model=list(psi~Hab,p~1),data=KAPE,type="so")
mod6_KAPE<-occMod(model=list(psi~Hab+Depth,p~1),data=KAPE,type="so")
mod7_KAPE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=KAPE,type="so")
mod8_KAPE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=KAPE,type="so")
mod9_KAPE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=KAPE,type="so")
mod10_KAPE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KAPE,type="so")
mod11_KAPE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KAPE,type="so")
mod12_KAPE<-occMod(model=list(psi~1,p~Effort),data=KAPE,type="so")
mod13_KAPE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KAPE,type="so")
mod14_KAPE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=KAPE,type="so")
mod15_KAPE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=KAPE,type="so")
mod16_KAPE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KAPE,type="so")
mod17_KAPE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=KAPE,type="so")
mod18_KAPE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KAPE,type="so")
mod19_KAPE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KAPE,type="so")
mod20_KAPE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=KAPE,type="so")

KAPE_models<-list(mod1_KAPE,mod2_KAPE,mod3_KAPE,mod4_KAPE,mod5_KAPE,mod6_KAPE,mod7_KAPE,mod8_KAPE,mod9_KAPE,mod10_KAPE,mod11_KAPE,mod12_KAPE,mod13_KAPE,mod14_KAPE,mod15_KAPE,mod16_KAPE,mod17_KAPE,mod18_KAPE,mod19_KAPE,mod20_KAPE)
KAPE_results<-createAicTable(KAPE_models)
summary(KAPE_results)
capture.output(KAPE_results,file="nwhi_KAPE.txt")

write.table((KAPE_results[["table"]]),file = "nwhi_KAPE_AICTable.csv",sep = ",")

KAPE.psi.ma<-modAvg(aic.tab=KAPE_results,param="psi",index = 1:nrow(KAPE_results$table),conf = 0.95,predict = F,global_nwhi)
KAPE.p.ma<-modAvg(aic.tab=KAPE_results,param="p",index = 1:nrow(KAPE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(KAPE.psi.ma,file="nwhi_KAPE_psi.csv",sep=",")
write.table(KAPE.p.ma,file="nwhi_KAPE_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/KUSA")
getwd()

KUSA_count<-read.csv("KUSA_count.csv")

KUSA_count<-data.frame(KUSA_count,row.names = 1)

KUSA<-createPao(data=KUSA_count,unitcov=hab,survcov=obs)

is.pao(KUSA)

names(KUSA)
class(KUSA)

KUSA$unitcov
KUSA$survcov

mod1_KUSA<-occMod(model=list(psi~1,p~1),data=KUSA,type="so")
mod2_KUSA<-occMod(model=list(psi~Lat,p~1),data=KUSA,type="so")
mod3_KUSA<-occMod(model=list(psi~Long,p~1),data=KUSA,type="so")
mod4_KUSA<-occMod(model=list(psi~Lat+Long,p~1),data=KUSA,type="so")
mod5_KUSA<-occMod(model=list(psi~Hab,p~1),data=KUSA,type="so")
mod6_KUSA<-occMod(model=list(psi~Hab+Depth,p~1),data=KUSA,type="so")
mod7_KUSA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=KUSA,type="so")
mod8_KUSA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=KUSA,type="so")
mod9_KUSA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=KUSA,type="so")
mod10_KUSA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KUSA,type="so")
mod11_KUSA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KUSA,type="so")
mod12_KUSA<-occMod(model=list(psi~1,p~Effort),data=KUSA,type="so")
mod13_KUSA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KUSA,type="so")
mod14_KUSA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=KUSA,type="so")
mod15_KUSA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=KUSA,type="so")
mod16_KUSA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KUSA,type="so")
mod17_KUSA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=KUSA,type="so")
mod18_KUSA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KUSA,type="so")
mod19_KUSA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KUSA,type="so")
mod20_KUSA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=KUSA,type="so")

KUSA_models<-list(mod1_KUSA,mod2_KUSA,mod3_KUSA,mod4_KUSA,mod5_KUSA,mod6_KUSA,mod7_KUSA,mod8_KUSA,mod9_KUSA,mod10_KUSA,mod11_KUSA,mod12_KUSA,mod13_KUSA,mod14_KUSA,mod15_KUSA,mod16_KUSA,mod17_KUSA,mod18_KUSA,mod19_KUSA,mod20_KUSA)
KUSA_results<-createAicTable(KUSA_models)
summary(KUSA_results)
capture.output(KUSA_results,file="nwhi_KUSA.txt")

write.table((KUSA_results[["table"]]),file = "nwhi_KUSA_AICTable.csv",sep = ",")

KUSA.psi.ma<-modAvg(aic.tab=KUSA_results,param="psi",index = 1:nrow(KUSA_results$table),conf = 0.95,predict = F,global_nwhi)
KUSA.p.ma<-modAvg(aic.tab=KUSA_results,param="p",index = 1:nrow(KUSA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(KUSA.psi.ma,file="nwhi_KUSA_psi.csv",sep=",")
write.table(KUSA.p.ma,file="nwhi_KUSA_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/KYCI")
getwd()

KYCI_count<-read.csv("KYCI_count.csv")

KYCI_count<-data.frame(KYCI_count,row.names = 1)

KYCI<-createPao(data=KYCI_count,unitcov=hab,survcov=obs)

is.pao(KYCI)

names(KYCI)
class(KYCI)

KYCI$unitcov
KYCI$survcov

mod1_KYCI<-occMod(model=list(psi~1,p~1),data=KYCI,type="so")
mod2_KYCI<-occMod(model=list(psi~Lat,p~1),data=KYCI,type="so")
mod3_KYCI<-occMod(model=list(psi~Long,p~1),data=KYCI,type="so")
mod4_KYCI<-occMod(model=list(psi~Lat+Long,p~1),data=KYCI,type="so")
mod5_KYCI<-occMod(model=list(psi~Hab,p~1),data=KYCI,type="so")
mod6_KYCI<-occMod(model=list(psi~Hab+Depth,p~1),data=KYCI,type="so")
mod7_KYCI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=KYCI,type="so")
mod8_KYCI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=KYCI,type="so")
mod9_KYCI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=KYCI,type="so")
mod10_KYCI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KYCI,type="so")
mod11_KYCI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KYCI,type="so")
mod12_KYCI<-occMod(model=list(psi~1,p~Effort),data=KYCI,type="so")
mod13_KYCI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KYCI,type="so")
mod14_KYCI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=KYCI,type="so")
mod15_KYCI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=KYCI,type="so")
mod16_KYCI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KYCI,type="so")
mod17_KYCI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=KYCI,type="so")
mod18_KYCI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KYCI,type="so")
mod19_KYCI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KYCI,type="so")
mod20_KYCI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=KYCI,type="so")

KYCI_models<-list(mod1_KYCI,mod2_KYCI,mod3_KYCI,mod4_KYCI,mod5_KYCI,mod6_KYCI,mod7_KYCI,mod8_KYCI,mod9_KYCI,mod10_KYCI,mod11_KYCI,mod12_KYCI,mod13_KYCI,mod14_KYCI,mod15_KYCI,mod16_KYCI,mod17_KYCI,mod18_KYCI,mod19_KYCI,mod20_KYCI)
KYCI_results<-createAicTable(KYCI_models)
summary(KYCI_results)
capture.output(KYCI_results,file="nwhi_KYCI.txt")

write.table((KYCI_results[["table"]]),file = "nwhi_KYCI_AICTable.csv",sep = ",")

KYCI.psi.ma<-modAvg(aic.tab=KYCI_results,param="psi",index = 1:nrow(KYCI_results$table),conf = 0.95,predict = F,global_nwhi)
KYCI.p.ma<-modAvg(aic.tab=KYCI_results,param="p",index = 1:nrow(KYCI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(KYCI.psi.ma,file="nwhi_KYCI_psi.csv",sep=",")
write.table(KYCI.p.ma,file="nwhi_KYCI_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/KYHA")
getwd()

KYHA_count<-read.csv("KYHA_count.csv")

KYHA_count<-data.frame(KYHA_count,row.names = 1)

KYHA<-createPao(data=KYHA_count,unitcov=hab,survcov=obs)

is.pao(KYHA)

names(KYHA)
class(KYHA)

KYHA$unitcov
KYHA$survcov

mod1_KYHA<-occMod(model=list(psi~1,p~1),data=KYHA,type="so")
mod2_KYHA<-occMod(model=list(psi~Lat,p~1),data=KYHA,type="so")
mod3_KYHA<-occMod(model=list(psi~Long,p~1),data=KYHA,type="so")
mod4_KYHA<-occMod(model=list(psi~Lat+Long,p~1),data=KYHA,type="so")
mod5_KYHA<-occMod(model=list(psi~Hab,p~1),data=KYHA,type="so")
mod6_KYHA<-occMod(model=list(psi~Hab+Depth,p~1),data=KYHA,type="so")
mod7_KYHA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=KYHA,type="so")
mod8_KYHA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=KYHA,type="so")
mod9_KYHA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=KYHA,type="so")
mod10_KYHA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KYHA,type="so")
mod11_KYHA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KYHA,type="so")
mod12_KYHA<-occMod(model=list(psi~1,p~Effort),data=KYHA,type="so")
mod13_KYHA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KYHA,type="so")
mod14_KYHA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=KYHA,type="so")
mod15_KYHA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=KYHA,type="so")
mod16_KYHA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KYHA,type="so")
mod17_KYHA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=KYHA,type="so")
mod18_KYHA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KYHA,type="so")
mod19_KYHA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KYHA,type="so")
mod20_KYHA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=KYHA,type="so")

KYHA_models<-list(mod1_KYHA,mod2_KYHA,mod3_KYHA,mod4_KYHA,mod5_KYHA,mod6_KYHA,mod7_KYHA,mod8_KYHA,mod9_KYHA,mod10_KYHA,mod11_KYHA,mod12_KYHA,mod13_KYHA,mod14_KYHA,mod15_KYHA,mod16_KYHA,mod17_KYHA,mod18_KYHA,mod19_KYHA,mod20_KYHA)
KYHA_results<-createAicTable(KYHA_models)
summary(KYHA_results)
capture.output(KYHA_results,file="nwhi_KYHA.txt")

write.table((KYHA_results[["table"]]),file = "nwhi_KYHA_AICTable.csv",sep = ",")

KYHA.psi.ma<-modAvg(aic.tab=KYHA_results,param="psi",index = 1:nrow(KYHA_results$table),conf = 0.95,predict = F,global_nwhi)
KYHA.p.ma<-modAvg(aic.tab=KYHA_results,param="p",index = 1:nrow(KYHA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(KYHA.psi.ma,file="nwhi_KYHA_psi.csv",sep=",")
write.table(KYHA.p.ma,file="nwhi_KYHA_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/KYSA")
getwd()

KYSA_count<-read.csv("KYSA_count.csv")

KYSA_count<-data.frame(KYSA_count,row.names = 1)

KYSA<-createPao(data=KYSA_count,unitcov=hab,survcov=obs)

is.pao(KYSA)

names(KYSA)
class(KYSA)

KYSA$unitcov
KYSA$survcov

mod1_KYSA<-occMod(model=list(psi~1,p~1),data=KYSA,type="so")
mod2_KYSA<-occMod(model=list(psi~Lat,p~1),data=KYSA,type="so")
mod3_KYSA<-occMod(model=list(psi~Long,p~1),data=KYSA,type="so")
mod4_KYSA<-occMod(model=list(psi~Lat+Long,p~1),data=KYSA,type="so")
mod5_KYSA<-occMod(model=list(psi~Hab,p~1),data=KYSA,type="so")
mod6_KYSA<-occMod(model=list(psi~Hab+Depth,p~1),data=KYSA,type="so")
mod7_KYSA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=KYSA,type="so")
mod8_KYSA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=KYSA,type="so")
mod9_KYSA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=KYSA,type="so")
mod10_KYSA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KYSA,type="so")
mod11_KYSA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KYSA,type="so")
mod12_KYSA<-occMod(model=list(psi~1,p~Effort),data=KYSA,type="so")
mod13_KYSA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KYSA,type="so")
mod14_KYSA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=KYSA,type="so")
mod15_KYSA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=KYSA,type="so")
mod16_KYSA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=KYSA,type="so")
mod17_KYSA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=KYSA,type="so")
mod18_KYSA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=KYSA,type="so")
mod19_KYSA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=KYSA,type="so")
mod20_KYSA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=KYSA,type="so")

KYSA_models<-list(mod1_KYSA,mod2_KYSA,mod3_KYSA,mod4_KYSA,mod5_KYSA,mod6_KYSA,mod7_KYSA,mod8_KYSA,mod9_KYSA,mod10_KYSA,mod11_KYSA,mod12_KYSA,mod13_KYSA,mod14_KYSA,mod15_KYSA,mod16_KYSA,mod17_KYSA,mod18_KYSA,mod19_KYSA,mod20_KYSA)
KYSA_results<-createAicTable(KYSA_models)
summary(KYSA_results)
capture.output(KYSA_results,file="nwhi_KYSA.txt")

write.table((KYSA_results[["table"]]),file = "nwhi_KYSA_AICTable.csv",sep = ",")

KYSA.psi.ma<-modAvg(aic.tab=KYSA_results,param="psi",index = 1:nrow(KYSA_results$table),conf = 0.95,predict = F,global_nwhi)
KYSA.p.ma<-modAvg(aic.tab=KYSA_results,param="p",index = 1:nrow(KYSA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(KYSA.psi.ma,file="nwhi_KYSA_psi.csv",sep=",")
write.table(KYSA.p.ma,file="nwhi_KYSA_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/LAPH")
getwd()

LAPH_count<-read.csv("LAPH_count.csv")

LAPH_count<-data.frame(LAPH_count,row.names = 1)

LAPH<-createPao(data=LAPH_count,unitcov=hab,survcov=obs)

is.pao(LAPH)

names(LAPH)
class(LAPH)

LAPH$unitcov
LAPH$survcov

mod1_LAPH<-occMod(model=list(psi~1,p~1),data=LAPH,type="so")
mod2_LAPH<-occMod(model=list(psi~Lat,p~1),data=LAPH,type="so")
mod3_LAPH<-occMod(model=list(psi~Long,p~1),data=LAPH,type="so")
mod4_LAPH<-occMod(model=list(psi~Lat+Long,p~1),data=LAPH,type="so")
mod5_LAPH<-occMod(model=list(psi~Hab,p~1),data=LAPH,type="so")
mod6_LAPH<-occMod(model=list(psi~Hab+Depth,p~1),data=LAPH,type="so")
mod7_LAPH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=LAPH,type="so")
mod8_LAPH<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=LAPH,type="so")
mod9_LAPH<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=LAPH,type="so")
mod10_LAPH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=LAPH,type="so")
mod11_LAPH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=LAPH,type="so")
mod12_LAPH<-occMod(model=list(psi~1,p~Effort),data=LAPH,type="so")
mod13_LAPH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=LAPH,type="so")
mod14_LAPH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=LAPH,type="so")
mod15_LAPH<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=LAPH,type="so")
mod16_LAPH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=LAPH,type="so")
mod17_LAPH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=LAPH,type="so")
mod18_LAPH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=LAPH,type="so")
mod19_LAPH<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=LAPH,type="so")
mod20_LAPH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=LAPH,type="so")

LAPH_models<-list(mod1_LAPH,mod2_LAPH,mod3_LAPH,mod4_LAPH,mod5_LAPH,mod6_LAPH,mod7_LAPH,mod8_LAPH,mod9_LAPH,mod10_LAPH,mod11_LAPH,mod12_LAPH,mod13_LAPH,mod14_LAPH,mod15_LAPH,mod16_LAPH,mod17_LAPH,mod18_LAPH,mod19_LAPH,mod20_LAPH)
LAPH_results<-createAicTable(LAPH_models)
summary(LAPH_results)
capture.output(LAPH_results,file="nwhi_LAPH.txt")

write.table((LAPH_results[["table"]]),file = "nwhi_LAPH_AICTable.csv",sep = ",")

LAPH.psi.ma<-modAvg(aic.tab=LAPH_results,param="psi",index = 1:nrow(LAPH_results$table),conf = 0.95,predict = F,global_nwhi)
LAPH.p.ma<-modAvg(aic.tab=LAPH_results,param="p",index = 1:nrow(LAPH_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(LAPH.psi.ma,file="nwhi_LAPH_psi.csv",sep=",")
write.table(LAPH.p.ma,file="nwhi_LAPH_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/LIZA")
getwd()

LIZA_count<-read.csv("LIZA_count.csv")

LIZA_count<-data.frame(LIZA_count,row.names = 1)

LIZA<-createPao(data=LIZA_count,unitcov=hab,survcov=obs)

is.pao(LIZA)

names(LIZA)
class(LIZA)

LIZA$unitcov
LIZA$survcov

mod1_LIZA<-occMod(model=list(psi~1,p~1),data=LIZA,type="so")
mod2_LIZA<-occMod(model=list(psi~Lat,p~1),data=LIZA,type="so")
mod3_LIZA<-occMod(model=list(psi~Long,p~1),data=LIZA,type="so")
mod4_LIZA<-occMod(model=list(psi~Lat+Long,p~1),data=LIZA,type="so")
mod5_LIZA<-occMod(model=list(psi~Hab,p~1),data=LIZA,type="so")
mod6_LIZA<-occMod(model=list(psi~Hab+Depth,p~1),data=LIZA,type="so")
mod7_LIZA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=LIZA,type="so")
mod8_LIZA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=LIZA,type="so")
mod9_LIZA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=LIZA,type="so")
mod10_LIZA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=LIZA,type="so")
mod11_LIZA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=LIZA,type="so")
mod12_LIZA<-occMod(model=list(psi~1,p~Effort),data=LIZA,type="so")
mod13_LIZA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=LIZA,type="so")
mod14_LIZA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=LIZA,type="so")
mod15_LIZA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=LIZA,type="so")
mod16_LIZA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=LIZA,type="so")
mod17_LIZA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=LIZA,type="so")
mod18_LIZA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=LIZA,type="so")
mod19_LIZA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=LIZA,type="so")
mod20_LIZA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=LIZA,type="so")

LIZA_models<-list(mod1_LIZA,mod2_LIZA,mod3_LIZA,mod4_LIZA,mod5_LIZA,mod6_LIZA,mod7_LIZA,mod8_LIZA,mod9_LIZA,mod10_LIZA,mod11_LIZA,mod12_LIZA,mod13_LIZA,mod14_LIZA,mod15_LIZA,mod16_LIZA,mod17_LIZA,mod18_LIZA,mod19_LIZA,mod20_LIZA)
LIZA_results<-createAicTable(LIZA_models)
summary(LIZA_results)
capture.output(LIZA_results,file="nwhi_LIZA.txt")

write.table((LIZA_results[["table"]]),file = "nwhi_LIZA_AICTable.csv",sep = ",")

LIZA.psi.ma<-modAvg(aic.tab=LIZA_results,param="psi",index = 1:nrow(LIZA_results$table),conf = 0.95,predict = F,global_nwhi)
LIZA.p.ma<-modAvg(aic.tab=LIZA_results,param="p",index = 1:nrow(LIZA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(LIZA.psi.ma,file="nwhi_LIZA_psi.csv",sep=",")
write.table(LIZA.p.ma,file="nwhi_LIZA_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/LUKA")
getwd()

LUKA_count<-read.csv("LUKA_count.csv")

LUKA_count<-data.frame(LUKA_count,row.names = 1)

LUKA<-createPao(data=LUKA_count,unitcov=hab,survcov=obs)

is.pao(LUKA)

names(LUKA)
class(LUKA)

LUKA$unitcov
LUKA$survcov

mod1_LUKA<-occMod(model=list(psi~1,p~1),data=LUKA,type="so")
mod2_LUKA<-occMod(model=list(psi~Lat,p~1),data=LUKA,type="so")
mod3_LUKA<-occMod(model=list(psi~Long,p~1),data=LUKA,type="so")
mod4_LUKA<-occMod(model=list(psi~Lat+Long,p~1),data=LUKA,type="so")
mod5_LUKA<-occMod(model=list(psi~Hab,p~1),data=LUKA,type="so")
mod6_LUKA<-occMod(model=list(psi~Hab+Depth,p~1),data=LUKA,type="so")
mod7_LUKA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=LUKA,type="so")
mod8_LUKA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=LUKA,type="so")
mod9_LUKA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=LUKA,type="so")
mod10_LUKA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=LUKA,type="so")
mod11_LUKA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=LUKA,type="so")
mod12_LUKA<-occMod(model=list(psi~1,p~Effort),data=LUKA,type="so")
mod13_LUKA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=LUKA,type="so")
mod14_LUKA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=LUKA,type="so")
mod15_LUKA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=LUKA,type="so")
mod16_LUKA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=LUKA,type="so")
mod17_LUKA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=LUKA,type="so")
mod18_LUKA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=LUKA,type="so")
mod19_LUKA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=LUKA,type="so")
mod20_LUKA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=LUKA,type="so")

LUKA_models<-list(mod1_LUKA,mod2_LUKA,mod3_LUKA,mod4_LUKA,mod5_LUKA,mod6_LUKA,mod7_LUKA,mod8_LUKA,mod9_LUKA,mod10_LUKA,mod11_LUKA,mod12_LUKA,mod13_LUKA,mod14_LUKA,mod15_LUKA,mod16_LUKA,mod17_LUKA,mod18_LUKA,mod19_LUKA,mod20_LUKA)
LUKA_results<-createAicTable(LUKA_models)
summary(LUKA_results)
capture.output(LUKA_results,file="nwhi_LUKA.txt")

write.table((LUKA_results[["table"]]),file = "nwhi_LUKA_AICTable.csv",sep = ",")

LUKA.psi.ma<-modAvg(aic.tab=LUKA_results,param="psi",index = 1:nrow(LUKA_results$table),conf = 0.95,predict = F,global_nwhi)
LUKA.p.ma<-modAvg(aic.tab=LUKA_results,param="p",index = 1:nrow(LUKA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(LUKA.psi.ma,file="nwhi_LUKA_psi.csv",sep=",")
write.table(LUKA.p.ma,file="nwhi_LUKA_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MABI")
getwd()

MABI_count<-read.csv("MABI_count.csv")

MABI_count<-data.frame(MABI_count,row.names = 1)

MABI<-createPao(data=MABI_count,unitcov=hab,survcov=obs)

is.pao(MABI)

names(MABI)
class(MABI)

MABI$unitcov
MABI$survcov

mod1_MABI<-occMod(model=list(psi~1,p~1),data=MABI,type="so")
mod2_MABI<-occMod(model=list(psi~Lat,p~1),data=MABI,type="so")
mod3_MABI<-occMod(model=list(psi~Long,p~1),data=MABI,type="so")
mod4_MABI<-occMod(model=list(psi~Lat+Long,p~1),data=MABI,type="so")
mod5_MABI<-occMod(model=list(psi~Hab,p~1),data=MABI,type="so")
mod6_MABI<-occMod(model=list(psi~Hab+Depth,p~1),data=MABI,type="so")
mod7_MABI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MABI,type="so")
mod8_MABI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MABI,type="so")
mod9_MABI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MABI,type="so")
mod10_MABI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MABI,type="so")
mod11_MABI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MABI,type="so")
mod12_MABI<-occMod(model=list(psi~1,p~Effort),data=MABI,type="so")
mod13_MABI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MABI,type="so")
mod14_MABI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MABI,type="so")
mod15_MABI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MABI,type="so")
mod16_MABI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MABI,type="so")
mod17_MABI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MABI,type="so")
mod18_MABI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MABI,type="so")
mod19_MABI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MABI,type="so")
mod20_MABI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MABI,type="so")

MABI_models<-list(mod1_MABI,mod2_MABI,mod3_MABI,mod4_MABI,mod5_MABI,mod6_MABI,mod7_MABI,mod8_MABI,mod9_MABI,mod10_MABI,mod11_MABI,mod12_MABI,mod13_MABI,mod14_MABI,mod15_MABI,mod16_MABI,mod17_MABI,mod18_MABI,mod19_MABI,mod20_MABI)
MABI_results<-createAicTable(MABI_models)
summary(MABI_results)
capture.output(MABI_results,file="nwhi_MABI.txt")

write.table((MABI_results[["table"]]),file = "nwhi_MABI_AICTable.csv",sep = ",")

MABI.psi.ma<-modAvg(aic.tab=MABI_results,param="psi",index = 1:nrow(MABI_results$table),conf = 0.95,predict = F,global_nwhi)
MABI.p.ma<-modAvg(aic.tab=MABI_results,param="p",index = 1:nrow(MABI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MABI.psi.ma,file="nwhi_MABI_psi.csv",sep=",")
write.table(MABI.p.ma,file="nwhi_MABI_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MABR")
getwd()

MABR_count<-read.csv("MABR_count.csv")

MABR_count<-data.frame(MABR_count,row.names = 1)

MABR<-createPao(data=MABR_count,unitcov=hab,survcov=obs)

is.pao(MABR)

names(MABR)
class(MABR)

MABR$unitcov
MABR$survcov

mod1_MABR<-occMod(model=list(psi~1,p~1),data=MABR,type="so")
mod2_MABR<-occMod(model=list(psi~Lat,p~1),data=MABR,type="so")
mod3_MABR<-occMod(model=list(psi~Long,p~1),data=MABR,type="so")
mod4_MABR<-occMod(model=list(psi~Lat+Long,p~1),data=MABR,type="so")
mod5_MABR<-occMod(model=list(psi~Hab,p~1),data=MABR,type="so")
mod6_MABR<-occMod(model=list(psi~Hab+Depth,p~1),data=MABR,type="so")
mod7_MABR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MABR,type="so")
mod8_MABR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MABR,type="so")
mod9_MABR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MABR,type="so")
mod10_MABR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MABR,type="so")
mod11_MABR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MABR,type="so")
mod12_MABR<-occMod(model=list(psi~1,p~Effort),data=MABR,type="so")
mod13_MABR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MABR,type="so")
mod14_MABR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MABR,type="so")
mod15_MABR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MABR,type="so")
mod16_MABR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MABR,type="so")
mod17_MABR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MABR,type="so")
mod18_MABR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MABR,type="so")
mod19_MABR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MABR,type="so")
mod20_MABR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MABR,type="so")

MABR_models<-list(mod1_MABR,mod2_MABR,mod3_MABR,mod4_MABR,mod5_MABR,mod6_MABR,mod7_MABR,mod8_MABR,mod9_MABR,mod10_MABR,mod11_MABR,mod12_MABR,mod13_MABR,mod14_MABR,mod15_MABR,mod16_MABR,mod17_MABR,mod18_MABR,mod19_MABR,mod20_MABR)
MABR_results<-createAicTable(MABR_models)
summary(MABR_results)
capture.output(MABR_results,file="nwhi_MABR.txt")

write.table((MABR_results[["table"]]),file = "nwhi_MABR_AICTable.csv",sep = ",")

MABR.psi.ma<-modAvg(aic.tab=MABR_results,param="psi",index = 1:nrow(MABR_results$table),conf = 0.95,predict = F,global_nwhi)
MABR.p.ma<-modAvg(aic.tab=MABR_results,param="p",index = 1:nrow(MABR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MABR.psi.ma,file="nwhi_MABR_psi.csv",sep=",")
write.table(MABR.p.ma,file="nwhi_MABR_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MAGE")
getwd()

MAGE_count<-read.csv("MAGE_count.csv")

MAGE_count<-data.frame(MAGE_count,row.names = 1)

MAGE<-createPao(data=MAGE_count,unitcov=hab,survcov=obs)

is.pao(MAGE)

names(MAGE)
class(MAGE)

MAGE$unitcov
MAGE$survcov

mod1_MAGE<-occMod(model=list(psi~1,p~1),data=MAGE,type="so")
mod2_MAGE<-occMod(model=list(psi~Lat,p~1),data=MAGE,type="so")
mod3_MAGE<-occMod(model=list(psi~Long,p~1),data=MAGE,type="so")
mod4_MAGE<-occMod(model=list(psi~Lat+Long,p~1),data=MAGE,type="so")
mod5_MAGE<-occMod(model=list(psi~Hab,p~1),data=MAGE,type="so")
mod6_MAGE<-occMod(model=list(psi~Hab+Depth,p~1),data=MAGE,type="so")
mod7_MAGE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MAGE,type="so")
mod8_MAGE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MAGE,type="so")
mod9_MAGE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MAGE,type="so")
mod10_MAGE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MAGE,type="so")
mod11_MAGE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MAGE,type="so")
mod12_MAGE<-occMod(model=list(psi~1,p~Effort),data=MAGE,type="so")
mod13_MAGE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MAGE,type="so")
mod14_MAGE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MAGE,type="so")
mod15_MAGE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MAGE,type="so")
mod16_MAGE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MAGE,type="so")
mod17_MAGE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MAGE,type="so")
mod18_MAGE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MAGE,type="so")
mod19_MAGE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MAGE,type="so")
mod20_MAGE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MAGE,type="so")

MAGE_models<-list(mod1_MAGE,mod2_MAGE,mod3_MAGE,mod4_MAGE,mod5_MAGE,mod6_MAGE,mod7_MAGE,mod8_MAGE,mod9_MAGE,mod10_MAGE,mod11_MAGE,mod12_MAGE,mod13_MAGE,mod14_MAGE,mod15_MAGE,mod16_MAGE,mod17_MAGE,mod18_MAGE,mod19_MAGE,mod20_MAGE)
MAGE_results<-createAicTable(MAGE_models)
summary(MAGE_results)
capture.output(MAGE_results,file="nwhi_MAGE.txt")

write.table((MAGE_results[["table"]]),file = "nwhi_MAGE_AICTable.csv",sep = ",")

MAGE.psi.ma<-modAvg(aic.tab=MAGE_results,param="psi",index = 1:nrow(MAGE_results$table),conf = 0.95,predict = F,global_nwhi)
MAGE.p.ma<-modAvg(aic.tab=MAGE_results,param="p",index = 1:nrow(MAGE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MAGE.psi.ma,file="nwhi_MAGE_psi.csv",sep=",")
write.table(MAGE.p.ma,file="nwhi_MAGE_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MENI")
getwd()

MENI_count<-read.csv("MENI_count.csv")

MENI_count<-data.frame(MENI_count,row.names = 1)

MENI<-createPao(data=MENI_count,unitcov=hab,survcov=obs)

is.pao(MENI)

names(MENI)
class(MENI)

MENI$unitcov
MENI$survcov

mod1_MENI<-occMod(model=list(psi~1,p~1),data=MENI,type="so")
mod2_MENI<-occMod(model=list(psi~Lat,p~1),data=MENI,type="so")
mod3_MENI<-occMod(model=list(psi~Long,p~1),data=MENI,type="so")
mod4_MENI<-occMod(model=list(psi~Lat+Long,p~1),data=MENI,type="so")
mod5_MENI<-occMod(model=list(psi~Hab,p~1),data=MENI,type="so")
mod6_MENI<-occMod(model=list(psi~Hab+Depth,p~1),data=MENI,type="so")
mod7_MENI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MENI,type="so")
mod8_MENI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MENI,type="so")
mod9_MENI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MENI,type="so")
mod10_MENI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MENI,type="so")
mod11_MENI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MENI,type="so")
mod12_MENI<-occMod(model=list(psi~1,p~Effort),data=MENI,type="so")
mod13_MENI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MENI,type="so")
mod14_MENI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MENI,type="so")
mod15_MENI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MENI,type="so")
mod16_MENI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MENI,type="so")
mod17_MENI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MENI,type="so")
mod18_MENI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MENI,type="so")
mod19_MENI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MENI,type="so")
mod20_MENI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MENI,type="so")

MENI_models<-list(mod1_MENI,mod2_MENI,mod3_MENI,mod4_MENI,mod5_MENI,mod6_MENI,mod7_MENI,mod8_MENI,mod9_MENI,mod10_MENI,mod11_MENI,mod12_MENI,mod13_MENI,mod14_MENI,mod15_MENI,mod16_MENI,mod17_MENI,mod18_MENI,mod19_MENI,mod20_MENI)
MENI_results<-createAicTable(MENI_models)
summary(MENI_results)
capture.output(MENI_results,file="nwhi_MENI.txt")

write.table((MENI_results[["table"]]),file = "nwhi_MENI_AICTable.csv",sep = ",")

MENI.psi.ma<-modAvg(aic.tab=MENI_results,param="psi",index = 1:nrow(MENI_results$table),conf = 0.95,predict = F,global_nwhi)
MENI.p.ma<-modAvg(aic.tab=MENI_results,param="p",index = 1:nrow(MENI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MENI.psi.ma,file="nwhi_MENI_psi.csv",sep=",")
write.table(MENI.p.ma,file="nwhi_MENI_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MEVI")
getwd()

MEVI_count<-read.csv("MEVI_count.csv")

MEVI_count<-data.frame(MEVI_count,row.names = 1)

MEVI<-createPao(data=MEVI_count,unitcov=hab,survcov=obs)

is.pao(MEVI)

names(MEVI)
class(MEVI)

MEVI$unitcov
MEVI$survcov

mod1_MEVI<-occMod(model=list(psi~1,p~1),data=MEVI,type="so")
mod2_MEVI<-occMod(model=list(psi~Lat,p~1),data=MEVI,type="so")
mod3_MEVI<-occMod(model=list(psi~Long,p~1),data=MEVI,type="so")
mod4_MEVI<-occMod(model=list(psi~Lat+Long,p~1),data=MEVI,type="so")
mod5_MEVI<-occMod(model=list(psi~Hab,p~1),data=MEVI,type="so")
mod6_MEVI<-occMod(model=list(psi~Hab+Depth,p~1),data=MEVI,type="so")
mod7_MEVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MEVI,type="so")
mod8_MEVI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MEVI,type="so")
mod9_MEVI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MEVI,type="so")
mod10_MEVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MEVI,type="so")
mod11_MEVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MEVI,type="so")
mod12_MEVI<-occMod(model=list(psi~1,p~Effort),data=MEVI,type="so")
mod13_MEVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MEVI,type="so")
mod14_MEVI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MEVI,type="so")
mod15_MEVI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MEVI,type="so")
mod16_MEVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MEVI,type="so")
mod17_MEVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MEVI,type="so")
mod18_MEVI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MEVI,type="so")
mod19_MEVI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MEVI,type="so")
mod20_MEVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MEVI,type="so")

MEVI_models<-list(mod1_MEVI,mod2_MEVI,mod3_MEVI,mod4_MEVI,mod5_MEVI,mod6_MEVI,mod7_MEVI,mod8_MEVI,mod9_MEVI,mod10_MEVI,mod11_MEVI,mod12_MEVI,mod13_MEVI,mod14_MEVI,mod15_MEVI,mod16_MEVI,mod17_MEVI,mod18_MEVI,mod19_MEVI,mod20_MEVI)
MEVI_results<-createAicTable(MEVI_models)
summary(MEVI_results)
capture.output(MEVI_results,file="nwhi_MEVI.txt")

write.table((MEVI_results[["table"]]),file = "nwhi_MEVI_AICTable.csv",sep = ",")

MEVI.psi.ma<-modAvg(aic.tab=MEVI_results,param="psi",index = 1:nrow(MEVI_results$table),conf = 0.95,predict = F,global_nwhi)
MEVI.p.ma<-modAvg(aic.tab=MEVI_results,param="p",index = 1:nrow(MEVI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MEVI.psi.ma,file="nwhi_MEVI_psi.csv",sep=",")
write.table(MEVI.p.ma,file="nwhi_MEVI_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MOGR")
getwd()

MOGR_count<-read.csv("MOGR_count.csv")

MOGR_count<-data.frame(MOGR_count,row.names = 1)

MOGR<-createPao(data=MOGR_count,unitcov=hab,survcov=obs)

is.pao(MOGR)

names(MOGR)
class(MOGR)

MOGR$unitcov
MOGR$survcov

mod1_MOGR<-occMod(model=list(psi~1,p~1),data=MOGR,type="so")
mod2_MOGR<-occMod(model=list(psi~Lat,p~1),data=MOGR,type="so")
mod3_MOGR<-occMod(model=list(psi~Long,p~1),data=MOGR,type="so")
mod4_MOGR<-occMod(model=list(psi~Lat+Long,p~1),data=MOGR,type="so")
mod5_MOGR<-occMod(model=list(psi~Hab,p~1),data=MOGR,type="so")
mod6_MOGR<-occMod(model=list(psi~Hab+Depth,p~1),data=MOGR,type="so")
mod7_MOGR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MOGR,type="so")
mod8_MOGR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MOGR,type="so")
mod9_MOGR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MOGR,type="so")
mod10_MOGR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MOGR,type="so")
mod11_MOGR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MOGR,type="so")
mod12_MOGR<-occMod(model=list(psi~1,p~Effort),data=MOGR,type="so")
mod13_MOGR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MOGR,type="so")
mod14_MOGR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MOGR,type="so")
mod15_MOGR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MOGR,type="so")
mod16_MOGR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MOGR,type="so")
mod17_MOGR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MOGR,type="so")
mod18_MOGR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MOGR,type="so")
mod19_MOGR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MOGR,type="so")
mod20_MOGR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MOGR,type="so")

MOGR_models<-list(mod1_MOGR,mod2_MOGR,mod3_MOGR,mod4_MOGR,mod5_MOGR,mod6_MOGR,mod7_MOGR,mod8_MOGR,mod9_MOGR,mod10_MOGR,mod11_MOGR,mod12_MOGR,mod13_MOGR,mod14_MOGR,mod15_MOGR,mod16_MOGR,mod17_MOGR,mod18_MOGR,mod19_MOGR,mod20_MOGR)
MOGR_results<-createAicTable(MOGR_models)
summary(MOGR_results)
capture.output(MOGR_results,file="nwhi_MOGR.txt")

write.table((MOGR_results[["table"]]),file = "nwhi_MOGR_AICTable.csv",sep = ",")

MOGR.psi.ma<-modAvg(aic.tab=MOGR_results,param="psi",index = 1:nrow(MOGR_results$table),conf = 0.95,predict = F,global_nwhi)
MOGR.p.ma<-modAvg(aic.tab=MOGR_results,param="p",index = 1:nrow(MOGR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MOGR.psi.ma,file="nwhi_MOGR_psi.csv",sep=",")
write.table(MOGR.p.ma,file="nwhi_MOGR_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MORA")
getwd()

MORA_count<-read.csv("MORA_count.csv")

MORA_count<-data.frame(MORA_count,row.names = 1)

MORA<-createPao(data=MORA_count,unitcov=hab,survcov=obs)

is.pao(MORA)

names(MORA)
class(MORA)

MORA$unitcov
MORA$survcov

mod1_MORA<-occMod(model=list(psi~1,p~1),data=MORA,type="so")
mod2_MORA<-occMod(model=list(psi~Lat,p~1),data=MORA,type="so")
mod3_MORA<-occMod(model=list(psi~Long,p~1),data=MORA,type="so")
mod4_MORA<-occMod(model=list(psi~Lat+Long,p~1),data=MORA,type="so")
mod5_MORA<-occMod(model=list(psi~Hab,p~1),data=MORA,type="so")
mod6_MORA<-occMod(model=list(psi~Hab+Depth,p~1),data=MORA,type="so")
mod7_MORA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MORA,type="so")
mod8_MORA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MORA,type="so")
mod9_MORA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MORA,type="so")
mod10_MORA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MORA,type="so")
mod11_MORA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MORA,type="so")
mod12_MORA<-occMod(model=list(psi~1,p~Effort),data=MORA,type="so")
mod13_MORA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MORA,type="so")
mod14_MORA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MORA,type="so")
mod15_MORA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MORA,type="so")
mod16_MORA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MORA,type="so")
mod17_MORA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MORA,type="so")
mod18_MORA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MORA,type="so")
mod19_MORA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MORA,type="so")
mod20_MORA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MORA,type="so")

MORA_models<-list(mod1_MORA,mod2_MORA,mod3_MORA,mod4_MORA,mod5_MORA,mod6_MORA,mod7_MORA,mod8_MORA,mod9_MORA,mod10_MORA,mod11_MORA,mod12_MORA,mod13_MORA,mod14_MORA,mod15_MORA,mod16_MORA,mod17_MORA,mod18_MORA,mod19_MORA,mod20_MORA)
MORA_results<-createAicTable(MORA_models)
summary(MORA_results)
capture.output(MORA_results,file="nwhi_MORA.txt")

write.table((MORA_results[["table"]]),file = "nwhi_MORA_AICTable.csv",sep = ",")

MORA.psi.ma<-modAvg(aic.tab=MORA_results,param="psi",index = 1:nrow(MORA_results$table),conf = 0.95,predict = F,global_nwhi)
MORA.p.ma<-modAvg(aic.tab=MORA_results,param="p",index = 1:nrow(MORA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MORA.psi.ma,file="nwhi_MORA_psi.csv",sep=",")
write.table(MORA.p.ma,file="nwhi_MORA_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MUFL")
getwd()

MUFL_count<-read.csv("MUFL_count.csv")

MUFL_count<-data.frame(MUFL_count,row.names = 1)

MUFL<-createPao(data=MUFL_count,unitcov=hab,survcov=obs)

is.pao(MUFL)

names(MUFL)
class(MUFL)

MUFL$unitcov
MUFL$survcov

mod1_MUFL<-occMod(model=list(psi~1,p~1),data=MUFL,type="so")
mod2_MUFL<-occMod(model=list(psi~Lat,p~1),data=MUFL,type="so")
mod3_MUFL<-occMod(model=list(psi~Long,p~1),data=MUFL,type="so")
mod4_MUFL<-occMod(model=list(psi~Lat+Long,p~1),data=MUFL,type="so")
mod5_MUFL<-occMod(model=list(psi~Hab,p~1),data=MUFL,type="so")
mod6_MUFL<-occMod(model=list(psi~Hab+Depth,p~1),data=MUFL,type="so")
mod7_MUFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MUFL,type="so")
mod8_MUFL<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MUFL,type="so")
mod9_MUFL<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MUFL,type="so")
mod10_MUFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MUFL,type="so")
mod11_MUFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MUFL,type="so")
mod12_MUFL<-occMod(model=list(psi~1,p~Effort),data=MUFL,type="so")
mod13_MUFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MUFL,type="so")
mod14_MUFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MUFL,type="so")
mod15_MUFL<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MUFL,type="so")
mod16_MUFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MUFL,type="so")
mod17_MUFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MUFL,type="so")
mod18_MUFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MUFL,type="so")
mod19_MUFL<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MUFL,type="so")
mod20_MUFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MUFL,type="so")

MUFL_models<-list(mod1_MUFL,mod2_MUFL,mod3_MUFL,mod4_MUFL,mod5_MUFL,mod6_MUFL,mod7_MUFL,mod8_MUFL,mod9_MUFL,mod10_MUFL,mod11_MUFL,mod12_MUFL,mod13_MUFL,mod14_MUFL,mod15_MUFL,mod16_MUFL,mod17_MUFL,mod18_MUFL,mod19_MUFL,mod20_MUFL)
MUFL_results<-createAicTable(MUFL_models)
summary(MUFL_results)
capture.output(MUFL_results,file="nwhi_MUFL.txt")

write.table((MUFL_results[["table"]]),file = "nwhi_MUFL_AICTable.csv",sep = ",")

MUFL.psi.ma<-modAvg(aic.tab=MUFL_results,param="psi",index = 1:nrow(MUFL_results$table),conf = 0.95,predict = F,global_nwhi)
MUFL.p.ma<-modAvg(aic.tab=MUFL_results,param="p",index = 1:nrow(MUFL_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MUFL.psi.ma,file="nwhi_MUFL_psi.csv",sep=",")
write.table(MUFL.p.ma,file="nwhi_MUFL_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MUMI")
getwd()

MUMI_count<-read.csv("MUMI_count.csv")

MUMI_count<-data.frame(MUMI_count,row.names = 1)

MUMI<-createPao(data=MUMI_count,unitcov=hab,survcov=obs)

is.pao(MUMI)

names(MUMI)
class(MUMI)

MUMI$unitcov
MUMI$survcov

mod1_MUMI<-occMod(model=list(psi~1,p~1),data=MUMI,type="so")
mod2_MUMI<-occMod(model=list(psi~Lat,p~1),data=MUMI,type="so")
mod3_MUMI<-occMod(model=list(psi~Long,p~1),data=MUMI,type="so")
mod4_MUMI<-occMod(model=list(psi~Lat+Long,p~1),data=MUMI,type="so")
mod5_MUMI<-occMod(model=list(psi~Hab,p~1),data=MUMI,type="so")
mod6_MUMI<-occMod(model=list(psi~Hab+Depth,p~1),data=MUMI,type="so")
mod7_MUMI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MUMI,type="so")
mod8_MUMI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MUMI,type="so")
mod9_MUMI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MUMI,type="so")
mod10_MUMI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MUMI,type="so")
mod11_MUMI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MUMI,type="so")
mod12_MUMI<-occMod(model=list(psi~1,p~Effort),data=MUMI,type="so")
mod13_MUMI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MUMI,type="so")
mod14_MUMI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MUMI,type="so")
mod15_MUMI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MUMI,type="so")
mod16_MUMI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MUMI,type="so")
mod17_MUMI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MUMI,type="so")
mod18_MUMI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MUMI,type="so")
mod19_MUMI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MUMI,type="so")
mod20_MUMI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MUMI,type="so")

MUMI_models<-list(mod1_MUMI,mod2_MUMI,mod3_MUMI,mod4_MUMI,mod5_MUMI,mod6_MUMI,mod7_MUMI,mod8_MUMI,mod9_MUMI,mod10_MUMI,mod11_MUMI,mod12_MUMI,mod13_MUMI,mod14_MUMI,mod15_MUMI,mod16_MUMI,mod17_MUMI,mod18_MUMI,mod19_MUMI,mod20_MUMI)
MUMI_results<-createAicTable(MUMI_models)
summary(MUMI_results)
capture.output(MUMI_results,file="nwhi_MUMI.txt")

write.table((MUMI_results[["table"]]),file = "nwhi_MUMI_AICTable.csv",sep = ",")

MUMI.psi.ma<-modAvg(aic.tab=MUMI_results,param="psi",index = 1:nrow(MUMI_results$table),conf = 0.95,predict = F,global_nwhi)
MUMI.p.ma<-modAvg(aic.tab=MUMI_results,param="p",index = 1:nrow(MUMI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MUMI.psi.ma,file="nwhi_MUMI_psi.csv",sep=",")
write.table(MUMI.p.ma,file="nwhi_MUMI_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MUVA")
getwd()

MUVA_count<-read.csv("MUVA_count.csv")

MUVA_count<-data.frame(MUVA_count,row.names = 1)

MUVA<-createPao(data=MUVA_count,unitcov=hab,survcov=obs)

is.pao(MUVA)

names(MUVA)
class(MUVA)

MUVA$unitcov
MUVA$survcov

mod1_MUVA<-occMod(model=list(psi~1,p~1),data=MUVA,type="so")
mod2_MUVA<-occMod(model=list(psi~Lat,p~1),data=MUVA,type="so")
mod3_MUVA<-occMod(model=list(psi~Long,p~1),data=MUVA,type="so")
mod4_MUVA<-occMod(model=list(psi~Lat+Long,p~1),data=MUVA,type="so")
mod5_MUVA<-occMod(model=list(psi~Hab,p~1),data=MUVA,type="so")
mod6_MUVA<-occMod(model=list(psi~Hab+Depth,p~1),data=MUVA,type="so")
mod7_MUVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MUVA,type="so")
mod8_MUVA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MUVA,type="so")
mod9_MUVA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MUVA,type="so")
mod10_MUVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MUVA,type="so")
mod11_MUVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MUVA,type="so")
mod12_MUVA<-occMod(model=list(psi~1,p~Effort),data=MUVA,type="so")
mod13_MUVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MUVA,type="so")
mod14_MUVA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MUVA,type="so")
mod15_MUVA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MUVA,type="so")
mod16_MUVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MUVA,type="so")
mod17_MUVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MUVA,type="so")
mod18_MUVA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MUVA,type="so")
mod19_MUVA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MUVA,type="so")
mod20_MUVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MUVA,type="so")

MUVA_models<-list(mod1_MUVA,mod2_MUVA,mod3_MUVA,mod4_MUVA,mod5_MUVA,mod6_MUVA,mod7_MUVA,mod8_MUVA,mod9_MUVA,mod10_MUVA,mod11_MUVA,mod12_MUVA,mod13_MUVA,mod14_MUVA,mod15_MUVA,mod16_MUVA,mod17_MUVA,mod18_MUVA,mod19_MUVA,mod20_MUVA)
MUVA_results<-createAicTable(MUVA_models)
summary(MUVA_results)
capture.output(MUVA_results,file="nwhi_MUVA.txt")

write.table((MUVA_results[["table"]]),file = "nwhi_MUVA_AICTable.csv",sep = ",")

MUVA.psi.ma<-modAvg(aic.tab=MUVA_results,param="psi",index = 1:nrow(MUVA_results$table),conf = 0.95,predict = F,global_nwhi)
MUVA.p.ma<-modAvg(aic.tab=MUVA_results,param="p",index = 1:nrow(MUVA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MUVA.psi.ma,file="nwhi_MUVA_psi.csv",sep=",")
write.table(MUVA.p.ma,file="nwhi_MUVA_p.csv",sep=",")

##############################################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MYAM")
getwd()

MYAM_count<-read.csv("MYAM_count.csv")

MYAM_count<-data.frame(MYAM_count,row.names = 1)

MYAM<-createPao(data=MYAM_count,unitcov=hab,survcov=obs)

is.pao(MYAM)

names(MYAM)
class(MYAM)

MYAM$unitcov
MYAM$survcov

mod1_MYAM<-occMod(model=list(psi~1,p~1),data=MYAM,type="so")
mod2_MYAM<-occMod(model=list(psi~Lat,p~1),data=MYAM,type="so")
mod3_MYAM<-occMod(model=list(psi~Long,p~1),data=MYAM,type="so")
mod4_MYAM<-occMod(model=list(psi~Lat+Long,p~1),data=MYAM,type="so")
mod5_MYAM<-occMod(model=list(psi~Hab,p~1),data=MYAM,type="so")
mod6_MYAM<-occMod(model=list(psi~Hab+Depth,p~1),data=MYAM,type="so")
mod7_MYAM<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MYAM,type="so")
mod8_MYAM<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MYAM,type="so")
mod9_MYAM<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MYAM,type="so")
mod10_MYAM<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYAM,type="so")
mod11_MYAM<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYAM,type="so")
mod12_MYAM<-occMod(model=list(psi~1,p~Effort),data=MYAM,type="so")
mod13_MYAM<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYAM,type="so")
mod14_MYAM<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MYAM,type="so")
mod15_MYAM<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MYAM,type="so")
mod16_MYAM<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYAM,type="so")
mod17_MYAM<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MYAM,type="so")
mod18_MYAM<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYAM,type="so")
mod19_MYAM<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYAM,type="so")
mod20_MYAM<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MYAM,type="so")

MYAM_models<-list(mod1_MYAM,mod2_MYAM,mod3_MYAM,mod4_MYAM,mod5_MYAM,mod6_MYAM,mod7_MYAM,mod8_MYAM,mod9_MYAM,mod10_MYAM,mod11_MYAM,mod12_MYAM,mod13_MYAM,mod14_MYAM,mod15_MYAM,mod16_MYAM,mod17_MYAM,mod18_MYAM,mod19_MYAM,mod20_MYAM)
MYAM_results<-createAicTable(MYAM_models)
summary(MYAM_results)
capture.output(MYAM_results,file="nwhi_MYAM.txt")

write.table((MYAM_results[["table"]]),file = "nwhi_MYAM_AICTable.csv",sep = ",")

MYAM.psi.ma<-modAvg(aic.tab=MYAM_results,param="psi",index = 1:nrow(MYAM_results$table),conf = 0.95,predict = F,global_nwhi)
MYAM.p.ma<-modAvg(aic.tab=MYAM_results,param="p",index = 1:nrow(MYAM_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MYAM.psi.ma,file="nwhi_MYAM_psi.csv",sep=",")
write.table(MYAM.p.ma,file="nwhi_MYAM_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MYBE")
getwd()

MYBE_count<-read.csv("MYBE_count.csv")

MYBE_count<-data.frame(MYBE_count,row.names = 1)

MYBE<-createPao(data=MYBE_count,unitcov=hab,survcov=obs)

is.pao(MYBE)

names(MYBE)
class(MYBE)

MYBE$unitcov
MYBE$survcov

mod1_MYBE<-occMod(model=list(psi~1,p~1),data=MYBE,type="so")
mod2_MYBE<-occMod(model=list(psi~Lat,p~1),data=MYBE,type="so")
mod3_MYBE<-occMod(model=list(psi~Long,p~1),data=MYBE,type="so")
mod4_MYBE<-occMod(model=list(psi~Lat+Long,p~1),data=MYBE,type="so")
mod5_MYBE<-occMod(model=list(psi~Hab,p~1),data=MYBE,type="so")
mod6_MYBE<-occMod(model=list(psi~Hab+Depth,p~1),data=MYBE,type="so")
mod7_MYBE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MYBE,type="so")
mod8_MYBE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MYBE,type="so")
mod9_MYBE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MYBE,type="so")
mod10_MYBE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYBE,type="so")
mod11_MYBE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYBE,type="so")
mod12_MYBE<-occMod(model=list(psi~1,p~Effort),data=MYBE,type="so")
mod13_MYBE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYBE,type="so")
mod14_MYBE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MYBE,type="so")
mod15_MYBE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MYBE,type="so")
mod16_MYBE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYBE,type="so")
mod17_MYBE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MYBE,type="so")
mod18_MYBE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYBE,type="so")
mod19_MYBE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYBE,type="so")
mod20_MYBE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MYBE,type="so")

MYBE_models<-list(mod1_MYBE,mod2_MYBE,mod3_MYBE,mod4_MYBE,mod5_MYBE,mod6_MYBE,mod7_MYBE,mod8_MYBE,mod9_MYBE,mod10_MYBE,mod11_MYBE,mod12_MYBE,mod13_MYBE,mod14_MYBE,mod15_MYBE,mod16_MYBE,mod17_MYBE,mod18_MYBE,mod19_MYBE,mod20_MYBE)
MYBE_results<-createAicTable(MYBE_models)
summary(MYBE_results)
capture.output(MYBE_results,file="nwhi_MYBE.txt")

write.table((MYBE_results[["table"]]),file = "nwhi_MYBE_AICTable.csv",sep = ",")

MYBE.psi.ma<-modAvg(aic.tab=MYBE_results,param="psi",index = 1:nrow(MYBE_results$table),conf = 0.95,predict = F,global_nwhi)
MYBE.p.ma<-modAvg(aic.tab=MYBE_results,param="p",index = 1:nrow(MYBE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MYBE.psi.ma,file="nwhi_MYBE_psi.csv",sep=",")
write.table(MYBE.p.ma,file="nwhi_MYBE_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MYCH")
getwd()

MYCH_count<-read.csv("MYCH_count.csv")

MYCH_count<-data.frame(MYCH_count,row.names = 1)

MYCH<-createPao(data=MYCH_count,unitcov=hab,survcov=obs)

is.pao(MYCH)

names(MYCH)
class(MYCH)

MYCH$unitcov
MYCH$survcov

mod1_MYCH<-occMod(model=list(psi~1,p~1),data=MYCH,type="so")
mod2_MYCH<-occMod(model=list(psi~Lat,p~1),data=MYCH,type="so")
mod3_MYCH<-occMod(model=list(psi~Long,p~1),data=MYCH,type="so")
mod4_MYCH<-occMod(model=list(psi~Lat+Long,p~1),data=MYCH,type="so")
mod5_MYCH<-occMod(model=list(psi~Hab,p~1),data=MYCH,type="so")
mod6_MYCH<-occMod(model=list(psi~Hab+Depth,p~1),data=MYCH,type="so")
mod7_MYCH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MYCH,type="so")
mod8_MYCH<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MYCH,type="so")
mod9_MYCH<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MYCH,type="so")
mod10_MYCH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYCH,type="so")
mod11_MYCH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYCH,type="so")
mod12_MYCH<-occMod(model=list(psi~1,p~Effort),data=MYCH,type="so")
mod13_MYCH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYCH,type="so")
mod14_MYCH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MYCH,type="so")
mod15_MYCH<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MYCH,type="so")
mod16_MYCH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYCH,type="so")
mod17_MYCH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MYCH,type="so")
mod18_MYCH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYCH,type="so")
mod19_MYCH<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYCH,type="so")
mod20_MYCH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MYCH,type="so")

MYCH_models<-list(mod1_MYCH,mod2_MYCH,mod3_MYCH,mod4_MYCH,mod5_MYCH,mod6_MYCH,mod7_MYCH,mod8_MYCH,mod9_MYCH,mod10_MYCH,mod11_MYCH,mod12_MYCH,mod13_MYCH,mod14_MYCH,mod15_MYCH,mod16_MYCH,mod17_MYCH,mod18_MYCH,mod19_MYCH,mod20_MYCH)
MYCH_results<-createAicTable(MYCH_models)
summary(MYCH_results)
capture.output(MYCH_results,file="nwhi_MYCH.txt")

write.table((MYCH_results[["table"]]),file = "nwhi_MYCH_AICTable.csv",sep = ",")

MYCH.psi.ma<-modAvg(aic.tab=MYCH_results,param="psi",index = 1:nrow(MYCH_results$table),conf = 0.95,predict = F,global_nwhi)
MYCH.p.ma<-modAvg(aic.tab=MYCH_results,param="p",index = 1:nrow(MYCH_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MYCH.psi.ma,file="nwhi_MYCH_psi.csv",sep=",")
write.table(MYCH.p.ma,file="nwhi_MYCH_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MYKU")
getwd()

MYKU_count<-read.csv("MYKU_count.csv")

MYKU_count<-data.frame(MYKU_count,row.names = 1)

MYKU<-createPao(data=MYKU_count,unitcov=hab,survcov=obs)

is.pao(MYKU)

names(MYKU)
class(MYKU)

MYKU$unitcov
MYKU$survcov

mod1_MYKU<-occMod(model=list(psi~1,p~1),data=MYKU,type="so")
mod2_MYKU<-occMod(model=list(psi~Lat,p~1),data=MYKU,type="so")
mod3_MYKU<-occMod(model=list(psi~Long,p~1),data=MYKU,type="so")
mod4_MYKU<-occMod(model=list(psi~Lat+Long,p~1),data=MYKU,type="so")
mod5_MYKU<-occMod(model=list(psi~Hab,p~1),data=MYKU,type="so")
mod6_MYKU<-occMod(model=list(psi~Hab+Depth,p~1),data=MYKU,type="so")
mod7_MYKU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MYKU,type="so")
mod8_MYKU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MYKU,type="so")
mod9_MYKU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MYKU,type="so")
mod10_MYKU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYKU,type="so")
mod11_MYKU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYKU,type="so")
mod12_MYKU<-occMod(model=list(psi~1,p~Effort),data=MYKU,type="so")
mod13_MYKU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYKU,type="so")
mod14_MYKU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MYKU,type="so")
mod15_MYKU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MYKU,type="so")
mod16_MYKU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYKU,type="so")
mod17_MYKU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MYKU,type="so")
mod18_MYKU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYKU,type="so")
mod19_MYKU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYKU,type="so")
mod20_MYKU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MYKU,type="so")

MYKU_models<-list(mod1_MYKU,mod2_MYKU,mod3_MYKU,mod4_MYKU,mod5_MYKU,mod6_MYKU,mod7_MYKU,mod8_MYKU,mod9_MYKU,mod10_MYKU,mod11_MYKU,mod12_MYKU,mod13_MYKU,mod14_MYKU,mod15_MYKU,mod16_MYKU,mod17_MYKU,mod18_MYKU,mod19_MYKU,mod20_MYKU)
MYKU_results<-createAicTable(MYKU_models)
summary(MYKU_results)
capture.output(MYKU_results,file="nwhi_MYKU.txt")

write.table((MYKU_results[["table"]]),file = "nwhi_MYKU_AICTable.csv",sep = ",")

MYKU.psi.ma<-modAvg(aic.tab=MYKU_results,param="psi",index = 1:nrow(MYKU_results$table),conf = 0.95,predict = F,global_nwhi)
MYKU.p.ma<-modAvg(aic.tab=MYKU_results,param="p",index = 1:nrow(MYKU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MYKU.psi.ma,file="nwhi_MYKU_psi.csv",sep=",")
write.table(MYKU.p.ma,file="nwhi_MYKU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MYMA")
getwd()

MYMA_count<-read.csv("MYMA_count.csv")

MYMA_count<-data.frame(MYMA_count,row.names = 1)

MYMA<-createPao(data=MYMA_count,unitcov=hab,survcov=obs)

is.pao(MYMA)

names(MYMA)
class(MYMA)

MYMA$unitcov
MYMA$survcov

mod1_MYMA<-occMod(model=list(psi~1,p~1),data=MYMA,type="so")
mod2_MYMA<-occMod(model=list(psi~Lat,p~1),data=MYMA,type="so")
mod3_MYMA<-occMod(model=list(psi~Long,p~1),data=MYMA,type="so")
mod4_MYMA<-occMod(model=list(psi~Lat+Long,p~1),data=MYMA,type="so")
mod5_MYMA<-occMod(model=list(psi~Hab,p~1),data=MYMA,type="so")
mod6_MYMA<-occMod(model=list(psi~Hab+Depth,p~1),data=MYMA,type="so")
mod7_MYMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MYMA,type="so")
mod8_MYMA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MYMA,type="so")
mod9_MYMA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MYMA,type="so")
mod10_MYMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYMA,type="so")
mod11_MYMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYMA,type="so")
mod12_MYMA<-occMod(model=list(psi~1,p~Effort),data=MYMA,type="so")
mod13_MYMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYMA,type="so")
mod14_MYMA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MYMA,type="so")
mod15_MYMA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MYMA,type="so")
mod16_MYMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYMA,type="so")
mod17_MYMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MYMA,type="so")
mod18_MYMA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYMA,type="so")
mod19_MYMA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYMA,type="so")
mod20_MYMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MYMA,type="so")

MYMA_models<-list(mod1_MYMA,mod2_MYMA,mod3_MYMA,mod4_MYMA,mod5_MYMA,mod6_MYMA,mod7_MYMA,mod8_MYMA,mod9_MYMA,mod10_MYMA,mod11_MYMA,mod12_MYMA,mod13_MYMA,mod14_MYMA,mod15_MYMA,mod16_MYMA,mod17_MYMA,mod18_MYMA,mod19_MYMA,mod20_MYMA)
MYMA_results<-createAicTable(MYMA_models)
summary(MYMA_results)
capture.output(MYMA_results,file="nwhi_MYMA.txt")

write.table((MYMA_results[["table"]]),file = "nwhi_MYMA_AICTable.csv",sep = ",")

MYMA.psi.ma<-modAvg(aic.tab=MYMA_results,param="psi",index = 1:nrow(MYMA_results$table),conf = 0.95,predict = F,global_nwhi)
MYMA.p.ma<-modAvg(aic.tab=MYMA_results,param="p",index = 1:nrow(MYMA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MYMA.psi.ma,file="nwhi_MYMA_psi.csv",sep=",")
write.table(MYMA.p.ma,file="nwhi_MYMA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MYSP")
getwd()

MYSP_count<-read.csv("MYSP_count.csv")

MYSP_count<-data.frame(MYSP_count,row.names = 1)

MYSP<-createPao(data=MYSP_count,unitcov=hab,survcov=obs)

is.pao(MYSP)

names(MYSP)
class(MYSP)

MYSP$unitcov
MYSP$survcov

mod1_MYSP<-occMod(model=list(psi~1,p~1),data=MYSP,type="so")
mod2_MYSP<-occMod(model=list(psi~Lat,p~1),data=MYSP,type="so")
mod3_MYSP<-occMod(model=list(psi~Long,p~1),data=MYSP,type="so")
mod4_MYSP<-occMod(model=list(psi~Lat+Long,p~1),data=MYSP,type="so")
mod5_MYSP<-occMod(model=list(psi~Hab,p~1),data=MYSP,type="so")
mod6_MYSP<-occMod(model=list(psi~Hab+Depth,p~1),data=MYSP,type="so")
mod7_MYSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MYSP,type="so")
mod8_MYSP<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MYSP,type="so")
mod9_MYSP<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MYSP,type="so")
mod10_MYSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYSP,type="so")
mod11_MYSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYSP,type="so")
mod12_MYSP<-occMod(model=list(psi~1,p~Effort),data=MYSP,type="so")
mod13_MYSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYSP,type="so")
mod14_MYSP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MYSP,type="so")
mod15_MYSP<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MYSP,type="so")
mod16_MYSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYSP,type="so")
mod17_MYSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MYSP,type="so")
mod18_MYSP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYSP,type="so")
mod19_MYSP<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYSP,type="so")
mod20_MYSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MYSP,type="so")

MYSP_models<-list(mod1_MYSP,mod2_MYSP,mod3_MYSP,mod4_MYSP,mod5_MYSP,mod6_MYSP,mod7_MYSP,mod8_MYSP,mod9_MYSP,mod10_MYSP,mod11_MYSP,mod12_MYSP,mod13_MYSP,mod14_MYSP,mod15_MYSP,mod16_MYSP,mod17_MYSP,mod18_MYSP,mod19_MYSP,mod20_MYSP)
MYSP_results<-createAicTable(MYSP_models)
summary(MYSP_results)
capture.output(MYSP_results,file="nwhi_MYSP.txt")

write.table((MYSP_results[["table"]]),file = "nwhi_MYSP_AICTable.csv",sep = ",")

MYSP.psi.ma<-modAvg(aic.tab=MYSP_results,param="psi",index = 1:nrow(MYSP_results$table),conf = 0.95,predict = F,global_nwhi)
MYSP.p.ma<-modAvg(aic.tab=MYSP_results,param="p",index = 1:nrow(MYSP_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MYSP.psi.ma,file="nwhi_MYSP_psi.csv",sep=",")
write.table(MYSP.p.ma,file="nwhi_MYSP_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/MYVI")
getwd()

MYVI_count<-read.csv("MYVI_count.csv")

MYVI_count<-data.frame(MYVI_count,row.names = 1)

MYVI<-createPao(data=MYVI_count,unitcov=hab,survcov=obs)

is.pao(MYVI)

names(MYVI)
class(MYVI)

MYVI$unitcov
MYVI$survcov

mod1_MYVI<-occMod(model=list(psi~1,p~1),data=MYVI,type="so")
mod2_MYVI<-occMod(model=list(psi~Lat,p~1),data=MYVI,type="so")
mod3_MYVI<-occMod(model=list(psi~Long,p~1),data=MYVI,type="so")
mod4_MYVI<-occMod(model=list(psi~Lat+Long,p~1),data=MYVI,type="so")
mod5_MYVI<-occMod(model=list(psi~Hab,p~1),data=MYVI,type="so")
mod6_MYVI<-occMod(model=list(psi~Hab+Depth,p~1),data=MYVI,type="so")
mod7_MYVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=MYVI,type="so")
mod8_MYVI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=MYVI,type="so")
mod9_MYVI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=MYVI,type="so")
mod10_MYVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYVI,type="so")
mod11_MYVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYVI,type="so")
mod12_MYVI<-occMod(model=list(psi~1,p~Effort),data=MYVI,type="so")
mod13_MYVI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYVI,type="so")
mod14_MYVI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=MYVI,type="so")
mod15_MYVI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=MYVI,type="so")
mod16_MYVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=MYVI,type="so")
mod17_MYVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=MYVI,type="so")
mod18_MYVI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=MYVI,type="so")
mod19_MYVI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=MYVI,type="so")
mod20_MYVI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=MYVI,type="so")

MYVI_models<-list(mod1_MYVI,mod2_MYVI,mod3_MYVI,mod4_MYVI,mod5_MYVI,mod6_MYVI,mod7_MYVI,mod8_MYVI,mod9_MYVI,mod10_MYVI,mod11_MYVI,mod12_MYVI,mod13_MYVI,mod14_MYVI,mod15_MYVI,mod16_MYVI,mod17_MYVI,mod18_MYVI,mod19_MYVI,mod20_MYVI)
MYVI_results<-createAicTable(MYVI_models)
summary(MYVI_results)
capture.output(MYVI_results,file="nwhi_MYVI.txt")

write.table((MYVI_results[["table"]]),file = "nwhi_MYVI_AICTable.csv",sep = ",")

MYVI.psi.ma<-modAvg(aic.tab=MYVI_results,param="psi",index = 1:nrow(MYVI_results$table),conf = 0.95,predict = F,global_nwhi)
MYVI.p.ma<-modAvg(aic.tab=MYVI_results,param="p",index = 1:nrow(MYVI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(MYVI.psi.ma,file="nwhi_MYVI_psi.csv",sep=",")
write.table(MYVI.p.ma,file="nwhi_MYVI_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NAAN")
getwd()

NAAN_count<-read.csv("NAAN_count.csv")

NAAN_count<-data.frame(NAAN_count,row.names = 1)

NAAN<-createPao(data=NAAN_count,unitcov=hab,survcov=obs)

is.pao(NAAN)

names(NAAN)
class(NAAN)

NAAN$unitcov
NAAN$survcov

mod1_NAAN<-occMod(model=list(psi~1,p~1),data=NAAN,type="so")
mod2_NAAN<-occMod(model=list(psi~Lat,p~1),data=NAAN,type="so")
mod3_NAAN<-occMod(model=list(psi~Long,p~1),data=NAAN,type="so")
mod4_NAAN<-occMod(model=list(psi~Lat+Long,p~1),data=NAAN,type="so")
mod5_NAAN<-occMod(model=list(psi~Hab,p~1),data=NAAN,type="so")
mod6_NAAN<-occMod(model=list(psi~Hab+Depth,p~1),data=NAAN,type="so")
mod7_NAAN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NAAN,type="so")
mod8_NAAN<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NAAN,type="so")
mod9_NAAN<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NAAN,type="so")
mod10_NAAN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NAAN,type="so")
mod11_NAAN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NAAN,type="so")
mod12_NAAN<-occMod(model=list(psi~1,p~Effort),data=NAAN,type="so")
mod13_NAAN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NAAN,type="so")
mod14_NAAN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NAAN,type="so")
mod15_NAAN<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NAAN,type="so")
mod16_NAAN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NAAN,type="so")
mod17_NAAN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NAAN,type="so")
mod18_NAAN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NAAN,type="so")
mod19_NAAN<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NAAN,type="so")
mod20_NAAN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NAAN,type="so")

NAAN_models<-list(mod1_NAAN,mod2_NAAN,mod3_NAAN,mod4_NAAN,mod5_NAAN,mod6_NAAN,mod7_NAAN,mod8_NAAN,mod9_NAAN,mod10_NAAN,mod11_NAAN,mod12_NAAN,mod13_NAAN,mod14_NAAN,mod15_NAAN,mod16_NAAN,mod17_NAAN,mod18_NAAN,mod19_NAAN,mod20_NAAN)
NAAN_results<-createAicTable(NAAN_models)
summary(NAAN_results)
capture.output(NAAN_results,file="nwhi_NAAN.txt")

write.table((NAAN_results[["table"]]),file = "nwhi_NAAN_AICTable.csv",sep = ",")

NAAN.psi.ma<-modAvg(aic.tab=NAAN_results,param="psi",index = 1:nrow(NAAN_results$table),conf = 0.95,predict = F,global_nwhi)
NAAN.p.ma<-modAvg(aic.tab=NAAN_results,param="p",index = 1:nrow(NAAN_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NAAN.psi.ma,file="nwhi_NAAN_psi.csv",sep=",")
write.table(NAAN.p.ma,file="nwhi_NAAN_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NABR")
getwd()

NABR_count<-read.csv("NABR_count.csv")

NABR_count<-data.frame(NABR_count,row.names = 1)

NABR<-createPao(data=NABR_count,unitcov=hab,survcov=obs)

is.pao(NABR)

names(NABR)
class(NABR)

NABR$unitcov
NABR$survcov

mod1_NABR<-occMod(model=list(psi~1,p~1),data=NABR,type="so")
mod2_NABR<-occMod(model=list(psi~Lat,p~1),data=NABR,type="so")
mod3_NABR<-occMod(model=list(psi~Long,p~1),data=NABR,type="so")
mod4_NABR<-occMod(model=list(psi~Lat+Long,p~1),data=NABR,type="so")
mod5_NABR<-occMod(model=list(psi~Hab,p~1),data=NABR,type="so")
mod6_NABR<-occMod(model=list(psi~Hab+Depth,p~1),data=NABR,type="so")
mod7_NABR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NABR,type="so")
mod8_NABR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NABR,type="so")
mod9_NABR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NABR,type="so")
mod10_NABR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NABR,type="so")
mod11_NABR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NABR,type="so")
mod12_NABR<-occMod(model=list(psi~1,p~Effort),data=NABR,type="so")
mod13_NABR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NABR,type="so")
mod14_NABR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NABR,type="so")
mod15_NABR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NABR,type="so")
mod16_NABR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NABR,type="so")
mod17_NABR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NABR,type="so")
mod18_NABR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NABR,type="so")
mod19_NABR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NABR,type="so")
mod20_NABR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NABR,type="so")

NABR_models<-list(mod1_NABR,mod2_NABR,mod3_NABR,mod4_NABR,mod5_NABR,mod6_NABR,mod7_NABR,mod8_NABR,mod9_NABR,mod10_NABR,mod11_NABR,mod12_NABR,mod13_NABR,mod14_NABR,mod15_NABR,mod16_NABR,mod17_NABR,mod18_NABR,mod19_NABR,mod20_NABR)
NABR_results<-createAicTable(NABR_models)
summary(NABR_results)
capture.output(NABR_results,file="nwhi_NABR.txt")

write.table((NABR_results[["table"]]),file = "nwhi_NABR_AICTable.csv",sep = ",")

NABR.psi.ma<-modAvg(aic.tab=NABR_results,param="psi",index = 1:nrow(NABR_results$table),conf = 0.95,predict = F,global_nwhi)
NABR.p.ma<-modAvg(aic.tab=NABR_results,param="p",index = 1:nrow(NABR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NABR.psi.ma,file="nwhi_NABR_psi.csv",sep=",")
write.table(NABR.p.ma,file="nwhi_NABR_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NAHE")
getwd()

NAHE_count<-read.csv("NAHE_count.csv")

NAHE_count<-data.frame(NAHE_count,row.names = 1)

NAHE<-createPao(data=NAHE_count,unitcov=hab,survcov=obs)

is.pao(NAHE)

names(NAHE)
class(NAHE)

NAHE$unitcov
NAHE$survcov

mod1_NAHE<-occMod(model=list(psi~1,p~1),data=NAHE,type="so")
mod2_NAHE<-occMod(model=list(psi~Lat,p~1),data=NAHE,type="so")
mod3_NAHE<-occMod(model=list(psi~Long,p~1),data=NAHE,type="so")
mod4_NAHE<-occMod(model=list(psi~Lat+Long,p~1),data=NAHE,type="so")
mod5_NAHE<-occMod(model=list(psi~Hab,p~1),data=NAHE,type="so")
mod6_NAHE<-occMod(model=list(psi~Hab+Depth,p~1),data=NAHE,type="so")
mod7_NAHE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NAHE,type="so")
mod8_NAHE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NAHE,type="so")
mod9_NAHE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NAHE,type="so")
mod10_NAHE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NAHE,type="so")
mod11_NAHE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NAHE,type="so")
mod12_NAHE<-occMod(model=list(psi~1,p~Effort),data=NAHE,type="so")
mod13_NAHE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NAHE,type="so")
mod14_NAHE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NAHE,type="so")
mod15_NAHE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NAHE,type="so")
mod16_NAHE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NAHE,type="so")
mod17_NAHE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NAHE,type="so")
mod18_NAHE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NAHE,type="so")
mod19_NAHE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NAHE,type="so")
mod20_NAHE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NAHE,type="so")

NAHE_models<-list(mod1_NAHE,mod2_NAHE,mod3_NAHE,mod4_NAHE,mod5_NAHE,mod6_NAHE,mod7_NAHE,mod8_NAHE,mod9_NAHE,mod10_NAHE,mod11_NAHE,mod12_NAHE,mod13_NAHE,mod14_NAHE,mod15_NAHE,mod16_NAHE,mod17_NAHE,mod18_NAHE,mod19_NAHE,mod20_NAHE)
NAHE_results<-createAicTable(NAHE_models)
summary(NAHE_results)
capture.output(NAHE_results,file="nwhi_NAHE.txt")

write.table((NAHE_results[["table"]]),file = "nwhi_NAHE_AICTable.csv",sep = ",")

NAHE.psi.ma<-modAvg(aic.tab=NAHE_results,param="psi",index = 1:nrow(NAHE_results$table),conf = 0.95,predict = F,global_nwhi)
NAHE.p.ma<-modAvg(aic.tab=NAHE_results,param="p",index = 1:nrow(NAHE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NAHE.psi.ma,file="nwhi_NAHE_psi.csv",sep=",")
write.table(NAHE.p.ma,file="nwhi_NAHE_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NALI")
getwd()

NALI_count<-read.csv("NALI_count.csv")

NALI_count<-data.frame(NALI_count,row.names = 1)

NALI<-createPao(data=NALI_count,unitcov=hab,survcov=obs)

is.pao(NALI)

names(NALI)
class(NALI)

NALI$unitcov
NALI$survcov

mod1_NALI<-occMod(model=list(psi~1,p~1),data=NALI,type="so")
mod2_NALI<-occMod(model=list(psi~Lat,p~1),data=NALI,type="so")
mod3_NALI<-occMod(model=list(psi~Long,p~1),data=NALI,type="so")
mod4_NALI<-occMod(model=list(psi~Lat+Long,p~1),data=NALI,type="so")
mod5_NALI<-occMod(model=list(psi~Hab,p~1),data=NALI,type="so")
mod6_NALI<-occMod(model=list(psi~Hab+Depth,p~1),data=NALI,type="so")
mod7_NALI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NALI,type="so")
mod8_NALI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NALI,type="so")
mod9_NALI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NALI,type="so")
mod10_NALI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NALI,type="so")
mod11_NALI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NALI,type="so")
mod12_NALI<-occMod(model=list(psi~1,p~Effort),data=NALI,type="so")
mod13_NALI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NALI,type="so")
mod14_NALI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NALI,type="so")
mod15_NALI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NALI,type="so")
mod16_NALI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NALI,type="so")
mod17_NALI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NALI,type="so")
mod18_NALI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NALI,type="so")
mod19_NALI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NALI,type="so")
mod20_NALI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NALI,type="so")

NALI_models<-list(mod1_NALI,mod2_NALI,mod3_NALI,mod4_NALI,mod5_NALI,mod6_NALI,mod7_NALI,mod8_NALI,mod9_NALI,mod10_NALI,mod11_NALI,mod12_NALI,mod13_NALI,mod14_NALI,mod15_NALI,mod16_NALI,mod17_NALI,mod18_NALI,mod19_NALI,mod20_NALI)
NALI_results<-createAicTable(NALI_models)
summary(NALI_results)
capture.output(NALI_results,file="nwhi_NALI.txt")

write.table((NALI_results[["table"]]),file = "nwhi_NALI_AICTable.csv",sep = ",")

NALI.psi.ma<-modAvg(aic.tab=NALI_results,param="psi",index = 1:nrow(NALI_results$table),conf = 0.95,predict = F,global_nwhi)
NALI.p.ma<-modAvg(aic.tab=NALI_results,param="p",index = 1:nrow(NALI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NALI.psi.ma,file="nwhi_NALI_psi.csv",sep=",")
write.table(NALI.p.ma,file="nwhi_NALI_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NAMA")
getwd()

NAMA_count<-read.csv("NAMA_count.csv")

NAMA_count<-data.frame(NAMA_count,row.names = 1)

NAMA<-createPao(data=NAMA_count,unitcov=hab,survcov=obs)

is.pao(NAMA)

names(NAMA)
class(NAMA)

NAMA$unitcov
NAMA$survcov

mod1_NAMA<-occMod(model=list(psi~1,p~1),data=NAMA,type="so")
mod2_NAMA<-occMod(model=list(psi~Lat,p~1),data=NAMA,type="so")
mod3_NAMA<-occMod(model=list(psi~Long,p~1),data=NAMA,type="so")
mod4_NAMA<-occMod(model=list(psi~Lat+Long,p~1),data=NAMA,type="so")
mod5_NAMA<-occMod(model=list(psi~Hab,p~1),data=NAMA,type="so")
mod6_NAMA<-occMod(model=list(psi~Hab+Depth,p~1),data=NAMA,type="so")
mod7_NAMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NAMA,type="so")
mod8_NAMA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NAMA,type="so")
mod9_NAMA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NAMA,type="so")
mod10_NAMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NAMA,type="so")
mod11_NAMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NAMA,type="so")
mod12_NAMA<-occMod(model=list(psi~1,p~Effort),data=NAMA,type="so")
mod13_NAMA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NAMA,type="so")
mod14_NAMA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NAMA,type="so")
mod15_NAMA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NAMA,type="so")
mod16_NAMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NAMA,type="so")
mod17_NAMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NAMA,type="so")
mod18_NAMA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NAMA,type="so")
mod19_NAMA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NAMA,type="so")
mod20_NAMA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NAMA,type="so")

NAMA_models<-list(mod1_NAMA,mod2_NAMA,mod3_NAMA,mod4_NAMA,mod5_NAMA,mod6_NAMA,mod7_NAMA,mod8_NAMA,mod9_NAMA,mod10_NAMA,mod11_NAMA,mod12_NAMA,mod13_NAMA,mod14_NAMA,mod15_NAMA,mod16_NAMA,mod17_NAMA,mod18_NAMA,mod19_NAMA,mod20_NAMA)
NAMA_results<-createAicTable(NAMA_models)
summary(NAMA_results)
capture.output(NAMA_results,file="nwhi_NAMA.txt")

write.table((NAMA_results[["table"]]),file = "nwhi_NAMA_AICTable.csv",sep = ",")

NAMA.psi.ma<-modAvg(aic.tab=NAMA_results,param="psi",index = 1:nrow(NAMA_results$table),conf = 0.95,predict = F,global_nwhi)
NAMA.p.ma<-modAvg(aic.tab=NAMA_results,param="p",index = 1:nrow(NAMA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NAMA.psi.ma,file="nwhi_NAMA_psi.csv",sep=",")
write.table(NAMA.p.ma,file="nwhi_NAMA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NAUN")
getwd()

NAUN_count<-read.csv("NAUN_count.csv")

NAUN_count<-data.frame(NAUN_count,row.names = 1)

NAUN<-createPao(data=NAUN_count,unitcov=hab,survcov=obs)

is.pao(NAUN)

names(NAUN)
class(NAUN)

NAUN$unitcov
NAUN$survcov

mod1_NAUN<-occMod(model=list(psi~1,p~1),data=NAUN,type="so")
mod2_NAUN<-occMod(model=list(psi~Lat,p~1),data=NAUN,type="so")
mod3_NAUN<-occMod(model=list(psi~Long,p~1),data=NAUN,type="so")
mod4_NAUN<-occMod(model=list(psi~Lat+Long,p~1),data=NAUN,type="so")
mod5_NAUN<-occMod(model=list(psi~Hab,p~1),data=NAUN,type="so")
mod6_NAUN<-occMod(model=list(psi~Hab+Depth,p~1),data=NAUN,type="so")
mod7_NAUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NAUN,type="so")
mod8_NAUN<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NAUN,type="so")
mod9_NAUN<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NAUN,type="so")
mod10_NAUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NAUN,type="so")
mod11_NAUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NAUN,type="so")
mod12_NAUN<-occMod(model=list(psi~1,p~Effort),data=NAUN,type="so")
mod13_NAUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NAUN,type="so")
mod14_NAUN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NAUN,type="so")
mod15_NAUN<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NAUN,type="so")
mod16_NAUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NAUN,type="so")
mod17_NAUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NAUN,type="so")
mod18_NAUN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NAUN,type="so")
mod19_NAUN<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NAUN,type="so")
mod20_NAUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NAUN,type="so")

NAUN_models<-list(mod1_NAUN,mod2_NAUN,mod3_NAUN,mod4_NAUN,mod5_NAUN,mod6_NAUN,mod7_NAUN,mod8_NAUN,mod9_NAUN,mod10_NAUN,mod11_NAUN,mod12_NAUN,mod13_NAUN,mod14_NAUN,mod15_NAUN,mod16_NAUN,mod17_NAUN,mod18_NAUN,mod19_NAUN,mod20_NAUN)
NAUN_results<-createAicTable(NAUN_models)
summary(NAUN_results)
capture.output(NAUN_results,file="nwhi_NAUN.txt")

write.table((NAUN_results[["table"]]),file = "nwhi_NAUN_AICTable.csv",sep = ",")

NAUN.psi.ma<-modAvg(aic.tab=NAUN_results,param="psi",index = 1:nrow(NAUN_results$table),conf = 0.95,predict = F,global_nwhi)
NAUN.p.ma<-modAvg(aic.tab=NAUN_results,param="p",index = 1:nrow(NAUN_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NAUN.psi.ma,file="nwhi_NAUN_psi.csv",sep=",")
write.table(NAUN.p.ma,file="nwhi_NAUN_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NEAU")
getwd()

NEAU_count<-read.csv("NEAU_count.csv")

NEAU_count<-data.frame(NEAU_count,row.names = 1)

NEAU<-createPao(data=NEAU_count,unitcov=hab,survcov=obs)

is.pao(NEAU)

names(NEAU)
class(NEAU)

NEAU$unitcov
NEAU$survcov

mod1_NEAU<-occMod(model=list(psi~1,p~1),data=NEAU,type="so")
mod2_NEAU<-occMod(model=list(psi~Lat,p~1),data=NEAU,type="so")
mod3_NEAU<-occMod(model=list(psi~Long,p~1),data=NEAU,type="so")
mod4_NEAU<-occMod(model=list(psi~Lat+Long,p~1),data=NEAU,type="so")
mod5_NEAU<-occMod(model=list(psi~Hab,p~1),data=NEAU,type="so")
mod6_NEAU<-occMod(model=list(psi~Hab+Depth,p~1),data=NEAU,type="so")
mod7_NEAU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NEAU,type="so")
mod8_NEAU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NEAU,type="so")
mod9_NEAU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NEAU,type="so")
mod10_NEAU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NEAU,type="so")
mod11_NEAU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NEAU,type="so")
mod12_NEAU<-occMod(model=list(psi~1,p~Effort),data=NEAU,type="so")
mod13_NEAU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NEAU,type="so")
mod14_NEAU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NEAU,type="so")
mod15_NEAU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NEAU,type="so")
mod16_NEAU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NEAU,type="so")
mod17_NEAU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NEAU,type="so")
mod18_NEAU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NEAU,type="so")
mod19_NEAU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NEAU,type="so")
mod20_NEAU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NEAU,type="so")

NEAU_models<-list(mod1_NEAU,mod2_NEAU,mod3_NEAU,mod4_NEAU,mod5_NEAU,mod6_NEAU,mod7_NEAU,mod8_NEAU,mod9_NEAU,mod10_NEAU,mod11_NEAU,mod12_NEAU,mod13_NEAU,mod14_NEAU,mod15_NEAU,mod16_NEAU,mod17_NEAU,mod18_NEAU,mod19_NEAU,mod20_NEAU)
NEAU_results<-createAicTable(NEAU_models)
summary(NEAU_results)
capture.output(NEAU_results,file="nwhi_NEAU.txt")

write.table((NEAU_results[["table"]]),file = "nwhi_NEAU_AICTable.csv",sep = ",")

NEAU.psi.ma<-modAvg(aic.tab=NEAU_results,param="psi",index = 1:nrow(NEAU_results$table),conf = 0.95,predict = F,global_nwhi)
NEAU.p.ma<-modAvg(aic.tab=NEAU_results,param="p",index = 1:nrow(NEAU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NEAU.psi.ma,file="nwhi_NEAU_psi.csv",sep=",")
write.table(NEAU.p.ma,file="nwhi_NEAU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NESA")
getwd()

NESA_count<-read.csv("NESA_count.csv")

NESA_count<-data.frame(NESA_count,row.names = 1)

NESA<-createPao(data=NESA_count,unitcov=hab,survcov=obs)

is.pao(NESA)

names(NESA)
class(NESA)

NESA$unitcov
NESA$survcov

mod1_NESA<-occMod(model=list(psi~1,p~1),data=NESA,type="so")
mod2_NESA<-occMod(model=list(psi~Lat,p~1),data=NESA,type="so")
mod3_NESA<-occMod(model=list(psi~Long,p~1),data=NESA,type="so")
mod4_NESA<-occMod(model=list(psi~Lat+Long,p~1),data=NESA,type="so")
mod5_NESA<-occMod(model=list(psi~Hab,p~1),data=NESA,type="so")
mod6_NESA<-occMod(model=list(psi~Hab+Depth,p~1),data=NESA,type="so")
mod7_NESA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NESA,type="so")
mod8_NESA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NESA,type="so")
mod9_NESA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NESA,type="so")
mod10_NESA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NESA,type="so")
mod11_NESA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NESA,type="so")
mod12_NESA<-occMod(model=list(psi~1,p~Effort),data=NESA,type="so")
mod13_NESA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NESA,type="so")
mod14_NESA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NESA,type="so")
mod15_NESA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NESA,type="so")
mod16_NESA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NESA,type="so")
mod17_NESA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NESA,type="so")
mod18_NESA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NESA,type="so")
mod19_NESA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NESA,type="so")
mod20_NESA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NESA,type="so")

NESA_models<-list(mod1_NESA,mod2_NESA,mod3_NESA,mod4_NESA,mod5_NESA,mod6_NESA,mod7_NESA,mod8_NESA,mod9_NESA,mod10_NESA,mod11_NESA,mod12_NESA,mod13_NESA,mod14_NESA,mod15_NESA,mod16_NESA,mod17_NESA,mod18_NESA,mod19_NESA,mod20_NESA)
NESA_results<-createAicTable(NESA_models)
summary(NESA_results)
capture.output(NESA_results,file="nwhi_NESA.txt")

write.table((NESA_results[["table"]]),file = "nwhi_NESA_AICTable.csv",sep = ",")

NESA.psi.ma<-modAvg(aic.tab=NESA_results,param="psi",index = 1:nrow(NESA_results$table),conf = 0.95,predict = F,global_nwhi)
NESA.p.ma<-modAvg(aic.tab=NESA_results,param="p",index = 1:nrow(NESA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NESA.psi.ma,file="nwhi_NESA_psi.csv",sep=",")
write.table(NESA.p.ma,file="nwhi_NESA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NESP")
getwd()

NESP_count<-read.csv("NESP_count.csv")

NESP_count<-data.frame(NESP_count,row.names = 1)

NESP<-createPao(data=NESP_count,unitcov=hab,survcov=obs)

is.pao(NESP)

names(NESP)
class(NESP)

NESP$unitcov
NESP$survcov

mod1_NESP<-occMod(model=list(psi~1,p~1),data=NESP,type="so")
mod2_NESP<-occMod(model=list(psi~Lat,p~1),data=NESP,type="so")
mod3_NESP<-occMod(model=list(psi~Long,p~1),data=NESP,type="so")
mod4_NESP<-occMod(model=list(psi~Lat+Long,p~1),data=NESP,type="so")
mod5_NESP<-occMod(model=list(psi~Hab,p~1),data=NESP,type="so")
mod6_NESP<-occMod(model=list(psi~Hab+Depth,p~1),data=NESP,type="so")
mod7_NESP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NESP,type="so")
mod8_NESP<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NESP,type="so")
mod9_NESP<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NESP,type="so")
mod10_NESP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NESP,type="so")
mod11_NESP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NESP,type="so")
mod12_NESP<-occMod(model=list(psi~1,p~Effort),data=NESP,type="so")
mod13_NESP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NESP,type="so")
mod14_NESP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NESP,type="so")
mod15_NESP<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NESP,type="so")
mod16_NESP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NESP,type="so")
mod17_NESP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NESP,type="so")
mod18_NESP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NESP,type="so")
mod19_NESP<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NESP,type="so")
mod20_NESP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NESP,type="so")

NESP_models<-list(mod1_NESP,mod2_NESP,mod3_NESP,mod4_NESP,mod5_NESP,mod6_NESP,mod7_NESP,mod8_NESP,mod9_NESP,mod10_NESP,mod11_NESP,mod12_NESP,mod13_NESP,mod14_NESP,mod15_NESP,mod16_NESP,mod17_NESP,mod18_NESP,mod19_NESP,mod20_NESP)
NESP_results<-createAicTable(NESP_models)
summary(NESP_results)
capture.output(NESP_results,file="nwhi_NESP.txt")

write.table((NESP_results[["table"]]),file = "nwhi_NESP_AICTable.csv",sep = ",")

NESP.psi.ma<-modAvg(aic.tab=NESP_results,param="psi",index = 1:nrow(NESP_results$table),conf = 0.95,predict = F,global_nwhi)
NESP.p.ma<-modAvg(aic.tab=NESP_results,param="p",index = 1:nrow(NESP_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NESP.psi.ma,file="nwhi_NESP_psi.csv",sep=",")
write.table(NESP.p.ma,file="nwhi_NESP_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/NOTA")
getwd()

NOTA_count<-read.csv("NOTA_count.csv")

NOTA_count<-data.frame(NOTA_count,row.names = 1)

NOTA<-createPao(data=NOTA_count,unitcov=hab,survcov=obs)

is.pao(NOTA)

names(NOTA)
class(NOTA)

NOTA$unitcov
NOTA$survcov

mod1_NOTA<-occMod(model=list(psi~1,p~1),data=NOTA,type="so")
mod2_NOTA<-occMod(model=list(psi~Lat,p~1),data=NOTA,type="so")
mod3_NOTA<-occMod(model=list(psi~Long,p~1),data=NOTA,type="so")
mod4_NOTA<-occMod(model=list(psi~Lat+Long,p~1),data=NOTA,type="so")
mod5_NOTA<-occMod(model=list(psi~Hab,p~1),data=NOTA,type="so")
mod6_NOTA<-occMod(model=list(psi~Hab+Depth,p~1),data=NOTA,type="so")
mod7_NOTA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=NOTA,type="so")
mod8_NOTA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=NOTA,type="so")
mod9_NOTA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=NOTA,type="so")
mod10_NOTA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NOTA,type="so")
mod11_NOTA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NOTA,type="so")
mod12_NOTA<-occMod(model=list(psi~1,p~Effort),data=NOTA,type="so")
mod13_NOTA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NOTA,type="so")
mod14_NOTA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=NOTA,type="so")
mod15_NOTA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=NOTA,type="so")
mod16_NOTA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=NOTA,type="so")
mod17_NOTA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=NOTA,type="so")
mod18_NOTA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=NOTA,type="so")
mod19_NOTA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=NOTA,type="so")
mod20_NOTA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=NOTA,type="so")

NOTA_models<-list(mod1_NOTA,mod2_NOTA,mod3_NOTA,mod4_NOTA,mod5_NOTA,mod6_NOTA,mod7_NOTA,mod8_NOTA,mod9_NOTA,mod10_NOTA,mod11_NOTA,mod12_NOTA,mod13_NOTA,mod14_NOTA,mod15_NOTA,mod16_NOTA,mod17_NOTA,mod18_NOTA,mod19_NOTA,mod20_NOTA)
NOTA_results<-createAicTable(NOTA_models)
summary(NOTA_results)
capture.output(NOTA_results,file="nwhi_NOTA.txt")

write.table((NOTA_results[["table"]]),file = "nwhi_NOTA_AICTable.csv",sep = ",")

NOTA.psi.ma<-modAvg(aic.tab=NOTA_results,param="psi",index = 1:nrow(NOTA_results$table),conf = 0.95,predict = F,global_nwhi)
NOTA.p.ma<-modAvg(aic.tab=NOTA_results,param="p",index = 1:nrow(NOTA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(NOTA.psi.ma,file="nwhi_NOTA_psi.csv",sep=",")
write.table(NOTA.p.ma,file="nwhi_NOTA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/OPFA")
getwd()

OPFA_count<-read.csv("OPFA_count.csv")

OPFA_count<-data.frame(OPFA_count,row.names = 1)

OPFA<-createPao(data=OPFA_count,unitcov=hab,survcov=obs)

is.pao(OPFA)

names(OPFA)
class(OPFA)

OPFA$unitcov
OPFA$survcov

mod1_OPFA<-occMod(model=list(psi~1,p~1),data=OPFA,type="so")
mod2_OPFA<-occMod(model=list(psi~Lat,p~1),data=OPFA,type="so")
mod3_OPFA<-occMod(model=list(psi~Long,p~1),data=OPFA,type="so")
mod4_OPFA<-occMod(model=list(psi~Lat+Long,p~1),data=OPFA,type="so")
mod5_OPFA<-occMod(model=list(psi~Hab,p~1),data=OPFA,type="so")
mod6_OPFA<-occMod(model=list(psi~Hab+Depth,p~1),data=OPFA,type="so")
mod7_OPFA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=OPFA,type="so")
mod8_OPFA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=OPFA,type="so")
mod9_OPFA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=OPFA,type="so")
mod10_OPFA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OPFA,type="so")
mod11_OPFA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OPFA,type="so")
mod12_OPFA<-occMod(model=list(psi~1,p~Effort),data=OPFA,type="so")
mod13_OPFA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OPFA,type="so")
mod14_OPFA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=OPFA,type="so")
mod15_OPFA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=OPFA,type="so")
mod16_OPFA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OPFA,type="so")
mod17_OPFA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=OPFA,type="so")
mod18_OPFA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OPFA,type="so")
mod19_OPFA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OPFA,type="so")
mod20_OPFA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=OPFA,type="so")

OPFA_models<-list(mod1_OPFA,mod2_OPFA,mod3_OPFA,mod4_OPFA,mod5_OPFA,mod6_OPFA,mod7_OPFA,mod8_OPFA,mod9_OPFA,mod10_OPFA,mod11_OPFA,mod12_OPFA,mod13_OPFA,mod14_OPFA,mod15_OPFA,mod16_OPFA,mod17_OPFA,mod18_OPFA,mod19_OPFA,mod20_OPFA)
OPFA_results<-createAicTable(OPFA_models)
summary(OPFA_results)
capture.output(OPFA_results,file="nwhi_OPFA.txt")

write.table((OPFA_results[["table"]]),file = "nwhi_OPFA_AICTable.csv",sep = ",")

OPFA.psi.ma<-modAvg(aic.tab=OPFA_results,param="psi",index = 1:nrow(OPFA_results$table),conf = 0.95,predict = F,global_nwhi)
OPFA.p.ma<-modAvg(aic.tab=OPFA_results,param="p",index = 1:nrow(OPFA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(OPFA.psi.ma,file="nwhi_OPFA_psi.csv",sep=",")
write.table(OPFA.p.ma,file="nwhi_OPFA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/OPPU")
getwd()

OPPU_count<-read.csv("OPPU_count.csv")

OPPU_count<-data.frame(OPPU_count,row.names = 1)

OPPU<-createPao(data=OPPU_count,unitcov=hab,survcov=obs)

is.pao(OPPU)

names(OPPU)
class(OPPU)

OPPU$unitcov
OPPU$survcov

mod1_OPPU<-occMod(model=list(psi~1,p~1),data=OPPU,type="so")
mod2_OPPU<-occMod(model=list(psi~Lat,p~1),data=OPPU,type="so")
mod3_OPPU<-occMod(model=list(psi~Long,p~1),data=OPPU,type="so")
mod4_OPPU<-occMod(model=list(psi~Lat+Long,p~1),data=OPPU,type="so")
mod5_OPPU<-occMod(model=list(psi~Hab,p~1),data=OPPU,type="so")
mod6_OPPU<-occMod(model=list(psi~Hab+Depth,p~1),data=OPPU,type="so")
mod7_OPPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=OPPU,type="so")
mod8_OPPU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=OPPU,type="so")
mod9_OPPU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=OPPU,type="so")
mod10_OPPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OPPU,type="so")
mod11_OPPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OPPU,type="so")
mod12_OPPU<-occMod(model=list(psi~1,p~Effort),data=OPPU,type="so")
mod13_OPPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OPPU,type="so")
mod14_OPPU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=OPPU,type="so")
mod15_OPPU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=OPPU,type="so")
mod16_OPPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OPPU,type="so")
mod17_OPPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=OPPU,type="so")
mod18_OPPU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OPPU,type="so")
mod19_OPPU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OPPU,type="so")
mod20_OPPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=OPPU,type="so")

OPPU_models<-list(mod1_OPPU,mod2_OPPU,mod3_OPPU,mod4_OPPU,mod5_OPPU,mod6_OPPU,mod7_OPPU,mod8_OPPU,mod9_OPPU,mod10_OPPU,mod11_OPPU,mod12_OPPU,mod13_OPPU,mod14_OPPU,mod15_OPPU,mod16_OPPU,mod17_OPPU,mod18_OPPU,mod19_OPPU,mod20_OPPU)
OPPU_results<-createAicTable(OPPU_models)
summary(OPPU_results)
capture.output(OPPU_results,file="nwhi_OPPU.txt")

write.table((OPPU_results[["table"]]),file = "nwhi_OPPU_AICTable.csv",sep = ",")

OPPU.psi.ma<-modAvg(aic.tab=OPPU_results,param="psi",index = 1:nrow(OPPU_results$table),conf = 0.95,predict = F,global_nwhi)
OPPU.p.ma<-modAvg(aic.tab=OPPU_results,param="p",index = 1:nrow(OPPU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(OPPU.psi.ma,file="nwhi_OPPU_psi.csv",sep=",")
write.table(OPPU.p.ma,file="nwhi_OPPU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/OSME")
getwd()

OSME_count<-read.csv("OSME_count.csv")

OSME_count<-data.frame(OSME_count,row.names = 1)

OSME<-createPao(data=OSME_count,unitcov=hab,survcov=obs)

is.pao(OSME)

names(OSME)
class(OSME)

OSME$unitcov
OSME$survcov

mod1_OSME<-occMod(model=list(psi~1,p~1),data=OSME,type="so")
mod2_OSME<-occMod(model=list(psi~Lat,p~1),data=OSME,type="so")
mod3_OSME<-occMod(model=list(psi~Long,p~1),data=OSME,type="so")
mod4_OSME<-occMod(model=list(psi~Lat+Long,p~1),data=OSME,type="so")
mod5_OSME<-occMod(model=list(psi~Hab,p~1),data=OSME,type="so")
mod6_OSME<-occMod(model=list(psi~Hab+Depth,p~1),data=OSME,type="so")
mod7_OSME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=OSME,type="so")
mod8_OSME<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=OSME,type="so")
mod9_OSME<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=OSME,type="so")
mod10_OSME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OSME,type="so")
mod11_OSME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OSME,type="so")
mod12_OSME<-occMod(model=list(psi~1,p~Effort),data=OSME,type="so")
mod13_OSME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OSME,type="so")
mod14_OSME<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=OSME,type="so")
mod15_OSME<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=OSME,type="so")
mod16_OSME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OSME,type="so")
mod17_OSME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=OSME,type="so")
mod18_OSME<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OSME,type="so")
mod19_OSME<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OSME,type="so")
mod20_OSME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=OSME,type="so")

OSME_models<-list(mod1_OSME,mod2_OSME,mod3_OSME,mod4_OSME,mod5_OSME,mod6_OSME,mod7_OSME,mod8_OSME,mod9_OSME,mod10_OSME,mod11_OSME,mod12_OSME,mod13_OSME,mod14_OSME,mod15_OSME,mod16_OSME,mod17_OSME,mod18_OSME,mod19_OSME,mod20_OSME)
OSME_results<-createAicTable(OSME_models)
summary(OSME_results)
capture.output(OSME_results,file="nwhi_OSME.txt")

write.table((OSME_results[["table"]]),file = "nwhi_OSME_AICTable.csv",sep = ",")

OSME.psi.ma<-modAvg(aic.tab=OSME_results,param="psi",index = 1:nrow(OSME_results$table),conf = 0.95,predict = F,global_nwhi)
OSME.p.ma<-modAvg(aic.tab=OSME_results,param="p",index = 1:nrow(OSME_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(OSME.psi.ma,file="nwhi_OSME_psi.csv",sep=",")
write.table(OSME.p.ma,file="nwhi_OSME_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/OXBI")
getwd()

OXBI_count<-read.csv("OXBI_count.csv")

OXBI_count<-data.frame(OXBI_count,row.names = 1)

OXBI<-createPao(data=OXBI_count,unitcov=hab,survcov=obs)

is.pao(OXBI)

names(OXBI)
class(OXBI)

OXBI$unitcov
OXBI$survcov

mod1_OXBI<-occMod(model=list(psi~1,p~1),data=OXBI,type="so")
mod2_OXBI<-occMod(model=list(psi~Lat,p~1),data=OXBI,type="so")
mod3_OXBI<-occMod(model=list(psi~Long,p~1),data=OXBI,type="so")
mod4_OXBI<-occMod(model=list(psi~Lat+Long,p~1),data=OXBI,type="so")
mod5_OXBI<-occMod(model=list(psi~Hab,p~1),data=OXBI,type="so")
mod6_OXBI<-occMod(model=list(psi~Hab+Depth,p~1),data=OXBI,type="so")
mod7_OXBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=OXBI,type="so")
mod8_OXBI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=OXBI,type="so")
mod9_OXBI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=OXBI,type="so")
mod10_OXBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OXBI,type="so")
mod11_OXBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OXBI,type="so")
mod12_OXBI<-occMod(model=list(psi~1,p~Effort),data=OXBI,type="so")
mod13_OXBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OXBI,type="so")
mod14_OXBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=OXBI,type="so")
mod15_OXBI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=OXBI,type="so")
mod16_OXBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OXBI,type="so")
mod17_OXBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=OXBI,type="so")
mod18_OXBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OXBI,type="so")
mod19_OXBI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OXBI,type="so")
mod20_OXBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=OXBI,type="so")

OXBI_models<-list(mod1_OXBI,mod2_OXBI,mod3_OXBI,mod4_OXBI,mod5_OXBI,mod6_OXBI,mod7_OXBI,mod8_OXBI,mod9_OXBI,mod10_OXBI,mod11_OXBI,mod12_OXBI,mod13_OXBI,mod14_OXBI,mod15_OXBI,mod16_OXBI,mod17_OXBI,mod18_OXBI,mod19_OXBI,mod20_OXBI)
OXBI_results<-createAicTable(OXBI_models)
summary(OXBI_results)
capture.output(OXBI_results,file="nwhi_OXBI.txt")

write.table((OXBI_results[["table"]]),file = "nwhi_OXBI_AICTable.csv",sep = ",")

OXBI.psi.ma<-modAvg(aic.tab=OXBI_results,param="psi",index = 1:nrow(OXBI_results$table),conf = 0.95,predict = F,global_nwhi)
OXBI.p.ma<-modAvg(aic.tab=OXBI_results,param="p",index = 1:nrow(OXBI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(OXBI.psi.ma,file="nwhi_OXBI_psi.csv",sep=",")
write.table(OXBI.p.ma,file="nwhi_OXBI_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/OXUN")
getwd()

OXUN_count<-read.csv("OXUN_count.csv")

OXUN_count<-data.frame(OXUN_count,row.names = 1)

OXUN<-createPao(data=OXUN_count,unitcov=hab,survcov=obs)

is.pao(OXUN)

names(OXUN)
class(OXUN)

OXUN$unitcov
OXUN$survcov

mod1_OXUN<-occMod(model=list(psi~1,p~1),data=OXUN,type="so")
mod2_OXUN<-occMod(model=list(psi~Lat,p~1),data=OXUN,type="so")
mod3_OXUN<-occMod(model=list(psi~Long,p~1),data=OXUN,type="so")
mod4_OXUN<-occMod(model=list(psi~Lat+Long,p~1),data=OXUN,type="so")
mod5_OXUN<-occMod(model=list(psi~Hab,p~1),data=OXUN,type="so")
mod6_OXUN<-occMod(model=list(psi~Hab+Depth,p~1),data=OXUN,type="so")
mod7_OXUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=OXUN,type="so")
mod8_OXUN<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=OXUN,type="so")
mod9_OXUN<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=OXUN,type="so")
mod10_OXUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OXUN,type="so")
mod11_OXUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OXUN,type="so")
mod12_OXUN<-occMod(model=list(psi~1,p~Effort),data=OXUN,type="so")
mod13_OXUN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OXUN,type="so")
mod14_OXUN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=OXUN,type="so")
mod15_OXUN<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=OXUN,type="so")
mod16_OXUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=OXUN,type="so")
mod17_OXUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=OXUN,type="so")
mod18_OXUN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=OXUN,type="so")
mod19_OXUN<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=OXUN,type="so")
mod20_OXUN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=OXUN,type="so")

OXUN_models<-list(mod1_OXUN,mod2_OXUN,mod3_OXUN,mod4_OXUN,mod5_OXUN,mod6_OXUN,mod7_OXUN,mod8_OXUN,mod9_OXUN,mod10_OXUN,mod11_OXUN,mod12_OXUN,mod13_OXUN,mod14_OXUN,mod15_OXUN,mod16_OXUN,mod17_OXUN,mod18_OXUN,mod19_OXUN,mod20_OXUN)
OXUN_results<-createAicTable(OXUN_models)
summary(OXUN_results)
capture.output(OXUN_results,file="nwhi_OXUN.txt")

write.table((OXUN_results[["table"]]),file = "nwhi_OXUN_AICTable.csv",sep = ",")

OXUN.psi.ma<-modAvg(aic.tab=OXUN_results,param="psi",index = 1:nrow(OXUN_results$table),conf = 0.95,predict = F,global_nwhi)
OXUN.p.ma<-modAvg(aic.tab=OXUN_results,param="p",index = 1:nrow(OXUN_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(OXUN.psi.ma,file="nwhi_OXUN_psi.csv",sep=",")
write.table(OXUN.p.ma,file="nwhi_OXUN_p.csv",sep=",")


#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PAAR")
getwd()

PAAR_count<-read.csv("PAAR_count.csv")

PAAR_count<-data.frame(PAAR_count,row.names = 1)

PAAR<-createPao(data=PAAR_count,unitcov=hab,survcov=obs)

is.pao(PAAR)

names(PAAR)
class(PAAR)

PAAR$unitcov
PAAR$survcov

mod1_PAAR<-occMod(model=list(psi~1,p~1),data=PAAR,type="so")
mod2_PAAR<-occMod(model=list(psi~Lat,p~1),data=PAAR,type="so")
mod3_PAAR<-occMod(model=list(psi~Long,p~1),data=PAAR,type="so")
mod4_PAAR<-occMod(model=list(psi~Lat+Long,p~1),data=PAAR,type="so")
mod5_PAAR<-occMod(model=list(psi~Hab,p~1),data=PAAR,type="so")
mod6_PAAR<-occMod(model=list(psi~Hab+Depth,p~1),data=PAAR,type="so")
mod7_PAAR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PAAR,type="so")
mod8_PAAR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PAAR,type="so")
mod9_PAAR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PAAR,type="so")
mod10_PAAR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAAR,type="so")
mod11_PAAR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAAR,type="so")
mod12_PAAR<-occMod(model=list(psi~1,p~Effort),data=PAAR,type="so")
mod13_PAAR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAAR,type="so")
mod14_PAAR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PAAR,type="so")
mod15_PAAR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PAAR,type="so")
mod16_PAAR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAAR,type="so")
mod17_PAAR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PAAR,type="so")
mod18_PAAR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAAR,type="so")
mod19_PAAR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAAR,type="so")
mod20_PAAR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PAAR,type="so")

PAAR_models<-list(mod1_PAAR,mod2_PAAR,mod3_PAAR,mod4_PAAR,mod5_PAAR,mod6_PAAR,mod7_PAAR,mod8_PAAR,mod9_PAAR,mod10_PAAR,mod11_PAAR,mod12_PAAR,mod13_PAAR,mod14_PAAR,mod15_PAAR,mod16_PAAR,mod17_PAAR,mod18_PAAR,mod19_PAAR,mod20_PAAR)
PAAR_results<-createAicTable(PAAR_models)
summary(PAAR_results)
capture.output(PAAR_results,file="nwhi_PAAR.txt")

write.table((PAAR_results[["table"]]),file = "nwhi_PAAR_AICTable.csv",sep = ",")

PAAR.psi.ma<-modAvg(aic.tab=PAAR_results,param="psi",index = 1:nrow(PAAR_results$table),conf = 0.95,predict = F,global_nwhi)
PAAR.p.ma<-modAvg(aic.tab=PAAR_results,param="p",index = 1:nrow(PAAR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PAAR.psi.ma,file="nwhi_PAAR_psi.csv",sep=",")
write.table(PAAR.p.ma,file="nwhi_PAAR_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PACH")
getwd()

PACH_count<-read.csv("PACH_count.csv")

PACH_count<-data.frame(PACH_count,row.names = 1)

PACH<-createPao(data=PACH_count,unitcov=hab,survcov=obs)

is.pao(PACH)

names(PACH)
class(PACH)

PACH$unitcov
PACH$survcov

mod1_PACH<-occMod(model=list(psi~1,p~1),data=PACH,type="so")
mod2_PACH<-occMod(model=list(psi~Lat,p~1),data=PACH,type="so")
mod3_PACH<-occMod(model=list(psi~Long,p~1),data=PACH,type="so")
mod4_PACH<-occMod(model=list(psi~Lat+Long,p~1),data=PACH,type="so")
mod5_PACH<-occMod(model=list(psi~Hab,p~1),data=PACH,type="so")
mod6_PACH<-occMod(model=list(psi~Hab+Depth,p~1),data=PACH,type="so")
mod7_PACH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PACH,type="so")
mod8_PACH<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PACH,type="so")
mod9_PACH<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PACH,type="so")
mod10_PACH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PACH,type="so")
mod11_PACH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PACH,type="so")
mod12_PACH<-occMod(model=list(psi~1,p~Effort),data=PACH,type="so")
mod13_PACH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PACH,type="so")
mod14_PACH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PACH,type="so")
mod15_PACH<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PACH,type="so")
mod16_PACH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PACH,type="so")
mod17_PACH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PACH,type="so")
mod18_PACH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PACH,type="so")
mod19_PACH<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PACH,type="so")
mod20_PACH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PACH,type="so")

PACH_models<-list(mod1_PACH,mod2_PACH,mod3_PACH,mod4_PACH,mod5_PACH,mod6_PACH,mod7_PACH,mod8_PACH,mod9_PACH,mod10_PACH,mod11_PACH,mod12_PACH,mod13_PACH,mod14_PACH,mod15_PACH,mod16_PACH,mod17_PACH,mod18_PACH,mod19_PACH,mod20_PACH)
PACH_results<-createAicTable(PACH_models)
summary(PACH_results)
capture.output(PACH_results,file="nwhi_PACH.txt")

write.table((PACH_results[["table"]]),file = "nwhi_PACH_AICTable.csv",sep = ",")

PACH.psi.ma<-modAvg(aic.tab=PACH_results,param="psi",index = 1:nrow(PACH_results$table),conf = 0.95,predict = F,global_nwhi)
PACH.p.ma<-modAvg(aic.tab=PACH_results,param="p",index = 1:nrow(PACH_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PACH.psi.ma,file="nwhi_PACH_psi.csv",sep=",")
write.table(PACH.p.ma,file="nwhi_PACH_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PACY")
getwd()

PACY_count<-read.csv("PACY_count.csv")

PACY_count<-data.frame(PACY_count,row.names = 1)

PACY<-createPao(data=PACY_count,unitcov=hab,survcov=obs)

is.pao(PACY)

names(PACY)
class(PACY)

PACY$unitcov
PACY$survcov

mod1_PACY<-occMod(model=list(psi~1,p~1),data=PACY,type="so")
mod2_PACY<-occMod(model=list(psi~Lat,p~1),data=PACY,type="so")
mod3_PACY<-occMod(model=list(psi~Long,p~1),data=PACY,type="so")
mod4_PACY<-occMod(model=list(psi~Lat+Long,p~1),data=PACY,type="so")
mod5_PACY<-occMod(model=list(psi~Hab,p~1),data=PACY,type="so")
mod6_PACY<-occMod(model=list(psi~Hab+Depth,p~1),data=PACY,type="so")
mod7_PACY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PACY,type="so")
mod8_PACY<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PACY,type="so")
mod9_PACY<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PACY,type="so")
mod10_PACY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PACY,type="so")
mod11_PACY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PACY,type="so")
mod12_PACY<-occMod(model=list(psi~1,p~Effort),data=PACY,type="so")
mod13_PACY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PACY,type="so")
mod14_PACY<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PACY,type="so")
mod15_PACY<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PACY,type="so")
mod16_PACY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PACY,type="so")
mod17_PACY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PACY,type="so")
mod18_PACY<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PACY,type="so")
mod19_PACY<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PACY,type="so")
mod20_PACY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PACY,type="so")

PACY_models<-list(mod1_PACY,mod2_PACY,mod3_PACY,mod4_PACY,mod5_PACY,mod6_PACY,mod7_PACY,mod8_PACY,mod9_PACY,mod10_PACY,mod11_PACY,mod12_PACY,mod13_PACY,mod14_PACY,mod15_PACY,mod16_PACY,mod17_PACY,mod18_PACY,mod19_PACY,mod20_PACY)
PACY_results<-createAicTable(PACY_models)
summary(PACY_results)
capture.output(PACY_results,file="nwhi_PACY.txt")

write.table((PACY_results[["table"]]),file = "nwhi_PACY_AICTable.csv",sep = ",")

PACY.psi.ma<-modAvg(aic.tab=PACY_results,param="psi",index = 1:nrow(PACY_results$table),conf = 0.95,predict = F,global_nwhi)
PACY.p.ma<-modAvg(aic.tab=PACY_results,param="p",index = 1:nrow(PACY_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PACY.psi.ma,file="nwhi_PACY_psi.csv",sep=",")
write.table(PACY.p.ma,file="nwhi_PACY_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PAFO")
getwd()

PAFO_count<-read.csv("PAFO_count.csv")

PAFO_count<-data.frame(PAFO_count,row.names = 1)

PAFO<-createPao(data=PAFO_count,unitcov=hab,survcov=obs)

is.pao(PAFO)

names(PAFO)
class(PAFO)

PAFO$unitcov
PAFO$survcov

mod1_PAFO<-occMod(model=list(psi~1,p~1),data=PAFO,type="so")
mod2_PAFO<-occMod(model=list(psi~Lat,p~1),data=PAFO,type="so")
mod3_PAFO<-occMod(model=list(psi~Long,p~1),data=PAFO,type="so")
mod4_PAFO<-occMod(model=list(psi~Lat+Long,p~1),data=PAFO,type="so")
mod5_PAFO<-occMod(model=list(psi~Hab,p~1),data=PAFO,type="so")
mod6_PAFO<-occMod(model=list(psi~Hab+Depth,p~1),data=PAFO,type="so")
mod7_PAFO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PAFO,type="so")
mod8_PAFO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PAFO,type="so")
mod9_PAFO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PAFO,type="so")
mod10_PAFO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAFO,type="so")
mod11_PAFO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAFO,type="so")
mod12_PAFO<-occMod(model=list(psi~1,p~Effort),data=PAFO,type="so")
mod13_PAFO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAFO,type="so")
mod14_PAFO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PAFO,type="so")
mod15_PAFO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PAFO,type="so")
mod16_PAFO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAFO,type="so")
mod17_PAFO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PAFO,type="so")
mod18_PAFO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAFO,type="so")
mod19_PAFO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAFO,type="so")
mod20_PAFO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PAFO,type="so")

PAFO_models<-list(mod1_PAFO,mod2_PAFO,mod3_PAFO,mod4_PAFO,mod5_PAFO,mod6_PAFO,mod7_PAFO,mod8_PAFO,mod9_PAFO,mod10_PAFO,mod11_PAFO,mod12_PAFO,mod13_PAFO,mod14_PAFO,mod15_PAFO,mod16_PAFO,mod17_PAFO,mod18_PAFO,mod19_PAFO,mod20_PAFO)
PAFO_results<-createAicTable(PAFO_models)
summary(PAFO_results)
capture.output(PAFO_results,file="nwhi_PAFO.txt")

write.table((PAFO_results[["table"]]),file = "nwhi_PAFO_AICTable.csv",sep = ",")

PAFO.psi.ma<-modAvg(aic.tab=PAFO_results,param="psi",index = 1:nrow(PAFO_results$table),conf = 0.95,predict = F,global_nwhi)
PAFO.p.ma<-modAvg(aic.tab=PAFO_results,param="p",index = 1:nrow(PAFO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PAFO.psi.ma,file="nwhi_PAFO_psi.csv",sep=",")
write.table(PAFO.p.ma,file="nwhi_PAFO_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PAIN")
getwd()

PAIN_count<-read.csv("PAIN_count.csv")

PAIN_count<-data.frame(PAIN_count,row.names = 1)

PAIN<-createPao(data=PAIN_count,unitcov=hab,survcov=obs)

is.pao(PAIN)

names(PAIN)
class(PAIN)

PAIN$unitcov
PAIN$survcov

mod1_PAIN<-occMod(model=list(psi~1,p~1),data=PAIN,type="so")
mod2_PAIN<-occMod(model=list(psi~Lat,p~1),data=PAIN,type="so")
mod3_PAIN<-occMod(model=list(psi~Long,p~1),data=PAIN,type="so")
mod4_PAIN<-occMod(model=list(psi~Lat+Long,p~1),data=PAIN,type="so")
mod5_PAIN<-occMod(model=list(psi~Hab,p~1),data=PAIN,type="so")
mod6_PAIN<-occMod(model=list(psi~Hab+Depth,p~1),data=PAIN,type="so")
mod7_PAIN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PAIN,type="so")
mod8_PAIN<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PAIN,type="so")
mod9_PAIN<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PAIN,type="so")
mod10_PAIN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAIN,type="so")
mod11_PAIN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAIN,type="so")
mod12_PAIN<-occMod(model=list(psi~1,p~Effort),data=PAIN,type="so")
mod13_PAIN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAIN,type="so")
mod14_PAIN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PAIN,type="so")
mod15_PAIN<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PAIN,type="so")
mod16_PAIN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAIN,type="so")
mod17_PAIN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PAIN,type="so")
mod18_PAIN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAIN,type="so")
mod19_PAIN<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAIN,type="so")
mod20_PAIN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PAIN,type="so")

PAIN_models<-list(mod1_PAIN,mod2_PAIN,mod3_PAIN,mod4_PAIN,mod5_PAIN,mod6_PAIN,mod7_PAIN,mod8_PAIN,mod9_PAIN,mod10_PAIN,mod11_PAIN,mod12_PAIN,mod13_PAIN,mod14_PAIN,mod15_PAIN,mod16_PAIN,mod17_PAIN,mod18_PAIN,mod19_PAIN,mod20_PAIN)
PAIN_results<-createAicTable(PAIN_models)
summary(PAIN_results)
capture.output(PAIN_results,file="nwhi_PAIN.txt")

write.table((PAIN_results[["table"]]),file = "nwhi_PAIN_AICTable.csv",sep = ",")

PAIN.psi.ma<-modAvg(aic.tab=PAIN_results,param="psi",index = 1:nrow(PAIN_results$table),conf = 0.95,predict = F,global_nwhi)
PAIN.p.ma<-modAvg(aic.tab=PAIN_results,param="p",index = 1:nrow(PAIN_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PAIN.psi.ma,file="nwhi_PAIN_psi.csv",sep=",")
write.table(PAIN.p.ma,file="nwhi_PAIN_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PAMU")
getwd()

PAMU_count<-read.csv("PAMU_count.csv")

PAMU_count<-data.frame(PAMU_count,row.names = 1)

PAMU<-createPao(data=PAMU_count,unitcov=hab,survcov=obs)

is.pao(PAMU)

names(PAMU)
class(PAMU)

PAMU$unitcov
PAMU$survcov

mod1_PAMU<-occMod(model=list(psi~1,p~1),data=PAMU,type="so")
mod2_PAMU<-occMod(model=list(psi~Lat,p~1),data=PAMU,type="so")
mod3_PAMU<-occMod(model=list(psi~Long,p~1),data=PAMU,type="so")
mod4_PAMU<-occMod(model=list(psi~Lat+Long,p~1),data=PAMU,type="so")
mod5_PAMU<-occMod(model=list(psi~Hab,p~1),data=PAMU,type="so")
mod6_PAMU<-occMod(model=list(psi~Hab+Depth,p~1),data=PAMU,type="so")
mod7_PAMU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PAMU,type="so")
mod8_PAMU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PAMU,type="so")
mod9_PAMU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PAMU,type="so")
mod10_PAMU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAMU,type="so")
mod11_PAMU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAMU,type="so")
mod12_PAMU<-occMod(model=list(psi~1,p~Effort),data=PAMU,type="so")
mod13_PAMU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAMU,type="so")
mod14_PAMU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PAMU,type="so")
mod15_PAMU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PAMU,type="so")
mod16_PAMU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAMU,type="so")
mod17_PAMU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PAMU,type="so")
mod18_PAMU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAMU,type="so")
mod19_PAMU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAMU,type="so")
mod20_PAMU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PAMU,type="so")

PAMU_models<-list(mod1_PAMU,mod2_PAMU,mod3_PAMU,mod4_PAMU,mod5_PAMU,mod6_PAMU,mod7_PAMU,mod8_PAMU,mod9_PAMU,mod10_PAMU,mod11_PAMU,mod12_PAMU,mod13_PAMU,mod14_PAMU,mod15_PAMU,mod16_PAMU,mod17_PAMU,mod18_PAMU,mod19_PAMU,mod20_PAMU)
PAMU_results<-createAicTable(PAMU_models)
summary(PAMU_results)
capture.output(PAMU_results,file="nwhi_PAMU.txt")

write.table((PAMU_results[["table"]]),file = "nwhi_PAMU_AICTable.csv",sep = ",")

PAMU.psi.ma<-modAvg(aic.tab=PAMU_results,param="psi",index = 1:nrow(PAMU_results$table),conf = 0.95,predict = F,global_nwhi)
PAMU.p.ma<-modAvg(aic.tab=PAMU_results,param="p",index = 1:nrow(PAMU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PAMU.psi.ma,file="nwhi_PAMU_psi.csv",sep=",")
write.table(PAMU.p.ma,file="nwhi_PAMU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PAPL")
getwd()

PAPL_count<-read.csv("PAPL_count.csv")

PAPL_count<-data.frame(PAPL_count,row.names = 1)

PAPL<-createPao(data=PAPL_count,unitcov=hab,survcov=obs)

is.pao(PAPL)

names(PAPL)
class(PAPL)

PAPL$unitcov
PAPL$survcov

mod1_PAPL<-occMod(model=list(psi~1,p~1),data=PAPL,type="so")
mod2_PAPL<-occMod(model=list(psi~Lat,p~1),data=PAPL,type="so")
mod3_PAPL<-occMod(model=list(psi~Long,p~1),data=PAPL,type="so")
mod4_PAPL<-occMod(model=list(psi~Lat+Long,p~1),data=PAPL,type="so")
mod5_PAPL<-occMod(model=list(psi~Hab,p~1),data=PAPL,type="so")
mod6_PAPL<-occMod(model=list(psi~Hab+Depth,p~1),data=PAPL,type="so")
mod7_PAPL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PAPL,type="so")
mod8_PAPL<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PAPL,type="so")
mod9_PAPL<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PAPL,type="so")
mod10_PAPL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAPL,type="so")
mod11_PAPL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAPL,type="so")
mod12_PAPL<-occMod(model=list(psi~1,p~Effort),data=PAPL,type="so")
mod13_PAPL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAPL,type="so")
mod14_PAPL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PAPL,type="so")
mod15_PAPL<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PAPL,type="so")
mod16_PAPL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAPL,type="so")
mod17_PAPL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PAPL,type="so")
mod18_PAPL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAPL,type="so")
mod19_PAPL<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAPL,type="so")
mod20_PAPL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PAPL,type="so")

PAPL_models<-list(mod1_PAPL,mod2_PAPL,mod3_PAPL,mod4_PAPL,mod5_PAPL,mod6_PAPL,mod7_PAPL,mod8_PAPL,mod9_PAPL,mod10_PAPL,mod11_PAPL,mod12_PAPL,mod13_PAPL,mod14_PAPL,mod15_PAPL,mod16_PAPL,mod17_PAPL,mod18_PAPL,mod19_PAPL,mod20_PAPL)
PAPL_results<-createAicTable(PAPL_models)
summary(PAPL_results)
capture.output(PAPL_results,file="nwhi_PAPL.txt")

write.table((PAPL_results[["table"]]),file = "nwhi_PAPL_AICTable.csv",sep = ",")

PAPL.psi.ma<-modAvg(aic.tab=PAPL_results,param="psi",index = 1:nrow(PAPL_results$table),conf = 0.95,predict = F,global_nwhi)
PAPL.p.ma<-modAvg(aic.tab=PAPL_results,param="p",index = 1:nrow(PAPL_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PAPL.psi.ma,file="nwhi_PAPL_psi.csv",sep=",")
write.table(PAPL.p.ma,file="nwhi_PAPL_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PAPO")
getwd()

PAPO_count<-read.csv("PAPO_count.csv")

PAPO_count<-data.frame(PAPO_count,row.names = 1)

PAPO<-createPao(data=PAPO_count,unitcov=hab,survcov=obs)

is.pao(PAPO)

names(PAPO)
class(PAPO)

PAPO$unitcov
PAPO$survcov

mod1_PAPO<-occMod(model=list(psi~1,p~1),data=PAPO,type="so")
mod2_PAPO<-occMod(model=list(psi~Lat,p~1),data=PAPO,type="so")
mod3_PAPO<-occMod(model=list(psi~Long,p~1),data=PAPO,type="so")
mod4_PAPO<-occMod(model=list(psi~Lat+Long,p~1),data=PAPO,type="so")
mod5_PAPO<-occMod(model=list(psi~Hab,p~1),data=PAPO,type="so")
mod6_PAPO<-occMod(model=list(psi~Hab+Depth,p~1),data=PAPO,type="so")
mod7_PAPO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PAPO,type="so")
mod8_PAPO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PAPO,type="so")
mod9_PAPO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PAPO,type="so")
mod10_PAPO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAPO,type="so")
mod11_PAPO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAPO,type="so")
mod12_PAPO<-occMod(model=list(psi~1,p~Effort),data=PAPO,type="so")
mod13_PAPO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAPO,type="so")
mod14_PAPO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PAPO,type="so")
mod15_PAPO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PAPO,type="so")
mod16_PAPO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PAPO,type="so")
mod17_PAPO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PAPO,type="so")
mod18_PAPO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PAPO,type="so")
mod19_PAPO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PAPO,type="so")
mod20_PAPO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PAPO,type="so")

PAPO_models<-list(mod1_PAPO,mod2_PAPO,mod3_PAPO,mod4_PAPO,mod5_PAPO,mod6_PAPO,mod7_PAPO,mod8_PAPO,mod9_PAPO,mod10_PAPO,mod11_PAPO,mod12_PAPO,mod13_PAPO,mod14_PAPO,mod15_PAPO,mod16_PAPO,mod17_PAPO,mod18_PAPO,mod19_PAPO,mod20_PAPO)
PAPO_results<-createAicTable(PAPO_models)
summary(PAPO_results)
capture.output(PAPO_results,file="nwhi_PAPO.txt")

write.table((PAPO_results[["table"]]),file = "nwhi_PAPO_AICTable.csv",sep = ",")

PAPO.psi.ma<-modAvg(aic.tab=PAPO_results,param="psi",index = 1:nrow(PAPO_results$table),conf = 0.95,predict = F,global_nwhi)
PAPO.p.ma<-modAvg(aic.tab=PAPO_results,param="p",index = 1:nrow(PAPO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PAPO.psi.ma,file="nwhi_PAPO_psi.csv",sep=",")
write.table(PAPO.p.ma,file="nwhi_PAPO_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PARR")
getwd()

PARR_count<-read.csv("PARR_count.csv")

PARR_count<-data.frame(PARR_count,row.names = 1)

PARR<-createPao(data=PARR_count,unitcov=hab,survcov=obs)

is.pao(PARR)

names(PARR)
class(PARR)

PARR$unitcov
PARR$survcov

mod1_PARR<-occMod(model=list(psi~1,p~1),data=PARR,type="so")
mod2_PARR<-occMod(model=list(psi~Lat,p~1),data=PARR,type="so")
mod3_PARR<-occMod(model=list(psi~Long,p~1),data=PARR,type="so")
mod4_PARR<-occMod(model=list(psi~Lat+Long,p~1),data=PARR,type="so")
mod5_PARR<-occMod(model=list(psi~Hab,p~1),data=PARR,type="so")
mod6_PARR<-occMod(model=list(psi~Hab+Depth,p~1),data=PARR,type="so")
mod7_PARR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PARR,type="so")
mod8_PARR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PARR,type="so")
mod9_PARR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PARR,type="so")
mod10_PARR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PARR,type="so")
mod11_PARR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PARR,type="so")
mod12_PARR<-occMod(model=list(psi~1,p~Effort),data=PARR,type="so")
mod13_PARR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PARR,type="so")
mod14_PARR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PARR,type="so")
mod15_PARR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PARR,type="so")
mod16_PARR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PARR,type="so")
mod17_PARR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PARR,type="so")
mod18_PARR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PARR,type="so")
mod19_PARR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PARR,type="so")
mod20_PARR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PARR,type="so")

PARR_models<-list(mod1_PARR,mod2_PARR,mod3_PARR,mod4_PARR,mod5_PARR,mod6_PARR,mod7_PARR,mod8_PARR,mod9_PARR,mod10_PARR,mod11_PARR,mod12_PARR,mod13_PARR,mod14_PARR,mod15_PARR,mod16_PARR,mod17_PARR,mod18_PARR,mod19_PARR,mod20_PARR)
PARR_results<-createAicTable(PARR_models)
summary(PARR_results)
capture.output(PARR_results,file="nwhi_PARR.txt")

write.table((PARR_results[["table"]]),file = "nwhi_PARR_AICTable.csv",sep = ",")

PARR.psi.ma<-modAvg(aic.tab=PARR_results,param="psi",index = 1:nrow(PARR_results$table),conf = 0.95,predict = F,global_nwhi)
PARR.p.ma<-modAvg(aic.tab=PARR_results,param="p",index = 1:nrow(PARR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PARR.psi.ma,file="nwhi_PARR_psi.csv",sep=",")
write.table(PARR.p.ma,file="nwhi_PARR_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PASC")
getwd()

PASC_count<-read.csv("PASC_count.csv")

PASC_count<-data.frame(PASC_count,row.names = 1)

PASC<-createPao(data=PASC_count,unitcov=hab,survcov=obs)

is.pao(PASC)

names(PASC)
class(PASC)

PASC$unitcov
PASC$survcov

mod1_PASC<-occMod(model=list(psi~1,p~1),data=PASC,type="so")
mod2_PASC<-occMod(model=list(psi~Lat,p~1),data=PASC,type="so")
mod3_PASC<-occMod(model=list(psi~Long,p~1),data=PASC,type="so")
mod4_PASC<-occMod(model=list(psi~Lat+Long,p~1),data=PASC,type="so")
mod5_PASC<-occMod(model=list(psi~Hab,p~1),data=PASC,type="so")
mod6_PASC<-occMod(model=list(psi~Hab+Depth,p~1),data=PASC,type="so")
mod7_PASC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PASC,type="so")
mod8_PASC<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PASC,type="so")
mod9_PASC<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PASC,type="so")
mod10_PASC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PASC,type="so")
mod11_PASC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PASC,type="so")
mod12_PASC<-occMod(model=list(psi~1,p~Effort),data=PASC,type="so")
mod13_PASC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PASC,type="so")
mod14_PASC<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PASC,type="so")
mod15_PASC<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PASC,type="so")
mod16_PASC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PASC,type="so")
mod17_PASC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PASC,type="so")
mod18_PASC<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PASC,type="so")
mod19_PASC<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PASC,type="so")
mod20_PASC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PASC,type="so")

PASC_models<-list(mod1_PASC,mod2_PASC,mod3_PASC,mod4_PASC,mod5_PASC,mod6_PASC,mod7_PASC,mod8_PASC,mod9_PASC,mod10_PASC,mod11_PASC,mod12_PASC,mod13_PASC,mod14_PASC,mod15_PASC,mod16_PASC,mod17_PASC,mod18_PASC,mod19_PASC,mod20_PASC)
PASC_results<-createAicTable(PASC_models)
summary(PASC_results)
capture.output(PASC_results,file="nwhi_PASC.txt")

write.table((PASC_results[["table"]]),file = "nwhi_PASC_AICTable.csv",sep = ",")

PASC.psi.ma<-modAvg(aic.tab=PASC_results,param="psi",index = 1:nrow(PASC_results$table),conf = 0.95,predict = F,global_nwhi)
PASC.p.ma<-modAvg(aic.tab=PASC_results,param="p",index = 1:nrow(PASC_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PASC.psi.ma,file="nwhi_PASC_psi.csv",sep=",")
write.table(PASC.p.ma,file="nwhi_PASC_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PEAS")
getwd()

PEAS_count<-read.csv("PEAS_count.csv")

PEAS_count<-data.frame(PEAS_count,row.names = 1)

PEAS<-createPao(data=PEAS_count,unitcov=hab,survcov=obs)

is.pao(PEAS)

names(PEAS)
class(PEAS)

PEAS$unitcov
PEAS$survcov

mod1_PEAS<-occMod(model=list(psi~1,p~1),data=PEAS,type="so")
mod2_PEAS<-occMod(model=list(psi~Lat,p~1),data=PEAS,type="so")
mod3_PEAS<-occMod(model=list(psi~Long,p~1),data=PEAS,type="so")
mod4_PEAS<-occMod(model=list(psi~Lat+Long,p~1),data=PEAS,type="so")
mod5_PEAS<-occMod(model=list(psi~Hab,p~1),data=PEAS,type="so")
mod6_PEAS<-occMod(model=list(psi~Hab+Depth,p~1),data=PEAS,type="so")
mod7_PEAS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PEAS,type="so")
mod8_PEAS<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PEAS,type="so")
mod9_PEAS<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PEAS,type="so")
mod10_PEAS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PEAS,type="so")
mod11_PEAS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PEAS,type="so")
mod12_PEAS<-occMod(model=list(psi~1,p~Effort),data=PEAS,type="so")
mod13_PEAS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PEAS,type="so")
mod14_PEAS<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PEAS,type="so")
mod15_PEAS<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PEAS,type="so")
mod16_PEAS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PEAS,type="so")
mod17_PEAS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PEAS,type="so")
mod18_PEAS<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PEAS,type="so")
mod19_PEAS<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PEAS,type="so")
mod20_PEAS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PEAS,type="so")

PEAS_models<-list(mod1_PEAS,mod2_PEAS,mod3_PEAS,mod4_PEAS,mod5_PEAS,mod6_PEAS,mod7_PEAS,mod8_PEAS,mod9_PEAS,mod10_PEAS,mod11_PEAS,mod12_PEAS,mod13_PEAS,mod14_PEAS,mod15_PEAS,mod16_PEAS,mod17_PEAS,mod18_PEAS,mod19_PEAS,mod20_PEAS)
PEAS_results<-createAicTable(PEAS_models)
summary(PEAS_results)
capture.output(PEAS_results,file="nwhi_PEAS.txt")

write.table((PEAS_results[["table"]]),file = "nwhi_PEAS_AICTable.csv",sep = ",")

PEAS.psi.ma<-modAvg(aic.tab=PEAS_results,param="psi",index = 1:nrow(PEAS_results$table),conf = 0.95,predict = F,global_nwhi)
PEAS.p.ma<-modAvg(aic.tab=PEAS_results,param="p",index = 1:nrow(PEAS_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PEAS.psi.ma,file="nwhi_PEAS_psi.csv",sep=",")
write.table(PEAS.p.ma,file="nwhi_PEAS_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PESP")
getwd()

PESP_count<-read.csv("PESP_count.csv")

PESP_count<-data.frame(PESP_count,row.names = 1)

PESP<-createPao(data=PESP_count,unitcov=hab,survcov=obs)

is.pao(PESP)

names(PESP)
class(PESP)

PESP$unitcov
PESP$survcov

mod1_PESP<-occMod(model=list(psi~1,p~1),data=PESP,type="so")
mod2_PESP<-occMod(model=list(psi~Lat,p~1),data=PESP,type="so")
mod3_PESP<-occMod(model=list(psi~Long,p~1),data=PESP,type="so")
mod4_PESP<-occMod(model=list(psi~Lat+Long,p~1),data=PESP,type="so")
mod5_PESP<-occMod(model=list(psi~Hab,p~1),data=PESP,type="so")
mod6_PESP<-occMod(model=list(psi~Hab+Depth,p~1),data=PESP,type="so")
mod7_PESP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PESP,type="so")
mod8_PESP<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PESP,type="so")
mod9_PESP<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PESP,type="so")
mod10_PESP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PESP,type="so")
mod11_PESP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PESP,type="so")
mod12_PESP<-occMod(model=list(psi~1,p~Effort),data=PESP,type="so")
mod13_PESP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PESP,type="so")
mod14_PESP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PESP,type="so")
mod15_PESP<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PESP,type="so")
mod16_PESP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PESP,type="so")
mod17_PESP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PESP,type="so")
mod18_PESP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PESP,type="so")
mod19_PESP<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PESP,type="so")
mod20_PESP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PESP,type="so")

PESP_models<-list(mod1_PESP,mod2_PESP,mod3_PESP,mod4_PESP,mod5_PESP,mod6_PESP,mod7_PESP,mod8_PESP,mod9_PESP,mod10_PESP,mod11_PESP,mod12_PESP,mod13_PESP,mod14_PESP,mod15_PESP,mod16_PESP,mod17_PESP,mod18_PESP,mod19_PESP,mod20_PESP)
PESP_results<-createAicTable(PESP_models)
summary(PESP_results)
capture.output(PESP_results,file="nwhi_PESP.txt")

write.table((PESP_results[["table"]]),file = "nwhi_PESP_AICTable.csv",sep = ",")

PESP.psi.ma<-modAvg(aic.tab=PESP_results,param="psi",index = 1:nrow(PESP_results$table),conf = 0.95,predict = F,global_nwhi)
PESP.p.ma<-modAvg(aic.tab=PESP_results,param="p",index = 1:nrow(PESP_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PESP.psi.ma,file="nwhi_PESP_psi.csv",sep=",")
write.table(PESP.p.ma,file="nwhi_PESP_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PLAR")
getwd()

PLAR_count<-read.csv("PLAR_count.csv")

PLAR_count<-data.frame(PLAR_count,row.names = 1)

PLAR<-createPao(data=PLAR_count,unitcov=hab,survcov=obs)

is.pao(PLAR)

names(PLAR)
class(PLAR)

PLAR$unitcov
PLAR$survcov

mod1_PLAR<-occMod(model=list(psi~1,p~1),data=PLAR,type="so")
mod2_PLAR<-occMod(model=list(psi~Lat,p~1),data=PLAR,type="so")
mod3_PLAR<-occMod(model=list(psi~Long,p~1),data=PLAR,type="so")
mod4_PLAR<-occMod(model=list(psi~Lat+Long,p~1),data=PLAR,type="so")
mod5_PLAR<-occMod(model=list(psi~Hab,p~1),data=PLAR,type="so")
mod6_PLAR<-occMod(model=list(psi~Hab+Depth,p~1),data=PLAR,type="so")
mod7_PLAR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PLAR,type="so")
mod8_PLAR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PLAR,type="so")
mod9_PLAR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PLAR,type="so")
mod10_PLAR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLAR,type="so")
mod11_PLAR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLAR,type="so")
mod12_PLAR<-occMod(model=list(psi~1,p~Effort),data=PLAR,type="so")
mod13_PLAR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLAR,type="so")
mod14_PLAR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PLAR,type="so")
mod15_PLAR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PLAR,type="so")
mod16_PLAR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLAR,type="so")
mod17_PLAR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PLAR,type="so")
mod18_PLAR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLAR,type="so")
mod19_PLAR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLAR,type="so")
mod20_PLAR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PLAR,type="so")

PLAR_models<-list(mod1_PLAR,mod2_PLAR,mod3_PLAR,mod4_PLAR,mod5_PLAR,mod6_PLAR,mod7_PLAR,mod8_PLAR,mod9_PLAR,mod10_PLAR,mod11_PLAR,mod12_PLAR,mod13_PLAR,mod14_PLAR,mod15_PLAR,mod16_PLAR,mod17_PLAR,mod18_PLAR,mod19_PLAR,mod20_PLAR)
PLAR_results<-createAicTable(PLAR_models)
summary(PLAR_results)
capture.output(PLAR_results,file="nwhi_PLAR.txt")

write.table((PLAR_results[["table"]]),file = "nwhi_PLAR_AICTable.csv",sep = ",")

PLAR.psi.ma<-modAvg(aic.tab=PLAR_results,param="psi",index = 1:nrow(PLAR_results$table),conf = 0.95,predict = F,global_nwhi)
PLAR.p.ma<-modAvg(aic.tab=PLAR_results,param="p",index = 1:nrow(PLAR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PLAR.psi.ma,file="nwhi_PLAR_psi.csv",sep=",")
write.table(PLAR.p.ma,file="nwhi_PLAR_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PLEW")
getwd()

PLEW_count<-read.csv("PLEW_count.csv")

PLEW_count<-data.frame(PLEW_count,row.names = 1)

PLEW<-createPao(data=PLEW_count,unitcov=hab,survcov=obs)

is.pao(PLEW)

names(PLEW)
class(PLEW)

PLEW$unitcov
PLEW$survcov

mod1_PLEW<-occMod(model=list(psi~1,p~1),data=PLEW,type="so")
mod2_PLEW<-occMod(model=list(psi~Lat,p~1),data=PLEW,type="so")
mod3_PLEW<-occMod(model=list(psi~Long,p~1),data=PLEW,type="so")
mod4_PLEW<-occMod(model=list(psi~Lat+Long,p~1),data=PLEW,type="so")
mod5_PLEW<-occMod(model=list(psi~Hab,p~1),data=PLEW,type="so")
mod6_PLEW<-occMod(model=list(psi~Hab+Depth,p~1),data=PLEW,type="so")
mod7_PLEW<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PLEW,type="so")
mod8_PLEW<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PLEW,type="so")
mod9_PLEW<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PLEW,type="so")
mod10_PLEW<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLEW,type="so")
mod11_PLEW<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLEW,type="so")
mod12_PLEW<-occMod(model=list(psi~1,p~Effort),data=PLEW,type="so")
mod13_PLEW<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLEW,type="so")
mod14_PLEW<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PLEW,type="so")
mod15_PLEW<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PLEW,type="so")
mod16_PLEW<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLEW,type="so")
mod17_PLEW<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PLEW,type="so")
mod18_PLEW<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLEW,type="so")
mod19_PLEW<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLEW,type="so")
mod20_PLEW<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PLEW,type="so")

PLEW_models<-list(mod1_PLEW,mod2_PLEW,mod3_PLEW,mod4_PLEW,mod5_PLEW,mod6_PLEW,mod7_PLEW,mod8_PLEW,mod9_PLEW,mod10_PLEW,mod11_PLEW,mod12_PLEW,mod13_PLEW,mod14_PLEW,mod15_PLEW,mod16_PLEW,mod17_PLEW,mod18_PLEW,mod19_PLEW,mod20_PLEW)
PLEW_results<-createAicTable(PLEW_models)
summary(PLEW_results)
capture.output(PLEW_results,file="nwhi_PLEW.txt")

write.table((PLEW_results[["table"]]),file = "nwhi_PLEW_AICTable.csv",sep = ",")

PLEW.psi.ma<-modAvg(aic.tab=PLEW_results,param="psi",index = 1:nrow(PLEW_results$table),conf = 0.95,predict = F,global_nwhi)
PLEW.p.ma<-modAvg(aic.tab=PLEW_results,param="p",index = 1:nrow(PLEW_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PLEW.psi.ma,file="nwhi_PLEW_psi.csv",sep=",")
write.table(PLEW.p.ma,file="nwhi_PLEW_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PLGO")
getwd()

PLGO_count<-read.csv("PLGO_count.csv")

PLGO_count<-data.frame(PLGO_count,row.names = 1)

PLGO<-createPao(data=PLGO_count,unitcov=hab,survcov=obs)

is.pao(PLGO)

names(PLGO)
class(PLGO)

PLGO$unitcov
PLGO$survcov

mod1_PLGO<-occMod(model=list(psi~1,p~1),data=PLGO,type="so")
mod2_PLGO<-occMod(model=list(psi~Lat,p~1),data=PLGO,type="so")
mod3_PLGO<-occMod(model=list(psi~Long,p~1),data=PLGO,type="so")
mod4_PLGO<-occMod(model=list(psi~Lat+Long,p~1),data=PLGO,type="so")
mod5_PLGO<-occMod(model=list(psi~Hab,p~1),data=PLGO,type="so")
mod6_PLGO<-occMod(model=list(psi~Hab+Depth,p~1),data=PLGO,type="so")
mod7_PLGO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PLGO,type="so")
mod8_PLGO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PLGO,type="so")
mod9_PLGO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PLGO,type="so")
mod10_PLGO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLGO,type="so")
mod11_PLGO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLGO,type="so")
mod12_PLGO<-occMod(model=list(psi~1,p~Effort),data=PLGO,type="so")
mod13_PLGO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLGO,type="so")
mod14_PLGO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PLGO,type="so")
mod15_PLGO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PLGO,type="so")
mod16_PLGO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLGO,type="so")
mod17_PLGO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PLGO,type="so")
mod18_PLGO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLGO,type="so")
mod19_PLGO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLGO,type="so")
mod20_PLGO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PLGO,type="so")

PLGO_models<-list(mod1_PLGO,mod2_PLGO,mod3_PLGO,mod4_PLGO,mod5_PLGO,mod6_PLGO,mod7_PLGO,mod8_PLGO,mod9_PLGO,mod10_PLGO,mod11_PLGO,mod12_PLGO,mod13_PLGO,mod14_PLGO,mod15_PLGO,mod16_PLGO,mod17_PLGO,mod18_PLGO,mod19_PLGO,mod20_PLGO)
PLGO_results<-createAicTable(PLGO_models)
summary(PLGO_results)
capture.output(PLGO_results,file="nwhi_PLGO.txt")

write.table((PLGO_results[["table"]]),file = "nwhi_PLGO_AICTable.csv",sep = ",")

PLGO.psi.ma<-modAvg(aic.tab=PLGO_results,param="psi",index = 1:nrow(PLGO_results$table),conf = 0.95,predict = F,global_nwhi)
PLGO.p.ma<-modAvg(aic.tab=PLGO_results,param="p",index = 1:nrow(PLGO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PLGO.psi.ma,file="nwhi_PLGO_psi.csv",sep=",")
write.table(PLGO.p.ma,file="nwhi_PLGO_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PLIM")
getwd()

PLIM_count<-read.csv("PLIM_count.csv")

PLIM_count<-data.frame(PLIM_count,row.names = 1)

PLIM<-createPao(data=PLIM_count,unitcov=hab,survcov=obs)

is.pao(PLIM)

names(PLIM)
class(PLIM)

PLIM$unitcov
PLIM$survcov

mod1_PLIM<-occMod(model=list(psi~1,p~1),data=PLIM,type="so")
mod2_PLIM<-occMod(model=list(psi~Lat,p~1),data=PLIM,type="so")
mod3_PLIM<-occMod(model=list(psi~Long,p~1),data=PLIM,type="so")
mod4_PLIM<-occMod(model=list(psi~Lat+Long,p~1),data=PLIM,type="so")
mod5_PLIM<-occMod(model=list(psi~Hab,p~1),data=PLIM,type="so")
mod6_PLIM<-occMod(model=list(psi~Hab+Depth,p~1),data=PLIM,type="so")
mod7_PLIM<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PLIM,type="so")
mod8_PLIM<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PLIM,type="so")
mod9_PLIM<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PLIM,type="so")
mod10_PLIM<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLIM,type="so")
mod11_PLIM<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLIM,type="so")
mod12_PLIM<-occMod(model=list(psi~1,p~Effort),data=PLIM,type="so")
mod13_PLIM<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLIM,type="so")
mod14_PLIM<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PLIM,type="so")
mod15_PLIM<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PLIM,type="so")
mod16_PLIM<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLIM,type="so")
mod17_PLIM<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PLIM,type="so")
mod18_PLIM<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLIM,type="so")
mod19_PLIM<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLIM,type="so")
mod20_PLIM<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PLIM,type="so")

PLIM_models<-list(mod1_PLIM,mod2_PLIM,mod3_PLIM,mod4_PLIM,mod5_PLIM,mod6_PLIM,mod7_PLIM,mod8_PLIM,mod9_PLIM,mod10_PLIM,mod11_PLIM,mod12_PLIM,mod13_PLIM,mod14_PLIM,mod15_PLIM,mod16_PLIM,mod17_PLIM,mod18_PLIM,mod19_PLIM,mod20_PLIM)
PLIM_results<-createAicTable(PLIM_models)
summary(PLIM_results)
capture.output(PLIM_results,file="nwhi_PLIM.txt")

write.table((PLIM_results[["table"]]),file = "nwhi_PLIM_AICTable.csv",sep = ",")

PLIM.psi.ma<-modAvg(aic.tab=PLIM_results,param="psi",index = 1:nrow(PLIM_results$table),conf = 0.95,predict = F,global_nwhi)
PLIM.p.ma<-modAvg(aic.tab=PLIM_results,param="p",index = 1:nrow(PLIM_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PLIM.psi.ma,file="nwhi_PLIM_psi.csv",sep=",")
write.table(PLIM.p.ma,file="nwhi_PLIM_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PLJO")
getwd()

PLJO_count<-read.csv("PLJO_count.csv")

PLJO_count<-data.frame(PLJO_count,row.names = 1)

PLJO<-createPao(data=PLJO_count,unitcov=hab,survcov=obs)

is.pao(PLJO)

names(PLJO)
class(PLJO)

PLJO$unitcov
PLJO$survcov

mod1_PLJO<-occMod(model=list(psi~1,p~1),data=PLJO,type="so")
mod2_PLJO<-occMod(model=list(psi~Lat,p~1),data=PLJO,type="so")
mod3_PLJO<-occMod(model=list(psi~Long,p~1),data=PLJO,type="so")
mod4_PLJO<-occMod(model=list(psi~Lat+Long,p~1),data=PLJO,type="so")
mod5_PLJO<-occMod(model=list(psi~Hab,p~1),data=PLJO,type="so")
mod6_PLJO<-occMod(model=list(psi~Hab+Depth,p~1),data=PLJO,type="so")
mod7_PLJO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PLJO,type="so")
mod8_PLJO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PLJO,type="so")
mod9_PLJO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PLJO,type="so")
mod10_PLJO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLJO,type="so")
mod11_PLJO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLJO,type="so")
mod12_PLJO<-occMod(model=list(psi~1,p~Effort),data=PLJO,type="so")
mod13_PLJO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLJO,type="so")
mod14_PLJO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PLJO,type="so")
mod15_PLJO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PLJO,type="so")
mod16_PLJO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PLJO,type="so")
mod17_PLJO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PLJO,type="so")
mod18_PLJO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PLJO,type="so")
mod19_PLJO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PLJO,type="so")
mod20_PLJO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PLJO,type="so")

PLJO_models<-list(mod1_PLJO,mod2_PLJO,mod3_PLJO,mod4_PLJO,mod5_PLJO,mod6_PLJO,mod7_PLJO,mod8_PLJO,mod9_PLJO,mod10_PLJO,mod11_PLJO,mod12_PLJO,mod13_PLJO,mod14_PLJO,mod15_PLJO,mod16_PLJO,mod17_PLJO,mod18_PLJO,mod19_PLJO,mod20_PLJO)
PLJO_results<-createAicTable(PLJO_models)
summary(PLJO_results)
capture.output(PLJO_results,file="nwhi_PLJO.txt")

write.table((PLJO_results[["table"]]),file = "nwhi_PLJO_AICTable.csv",sep = ",")

PLJO.psi.ma<-modAvg(aic.tab=PLJO_results,param="psi",index = 1:nrow(PLJO_results$table),conf = 0.95,predict = F,global_nwhi)
PLJO.p.ma<-modAvg(aic.tab=PLJO_results,param="p",index = 1:nrow(PLJO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PLJO.psi.ma,file="nwhi_PLJO_psi.csv",sep=",")
write.table(PLJO.p.ma,file="nwhi_PLJO_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PRME")
getwd()

PRME_count<-read.csv("PRME_count.csv")

PRME_count<-data.frame(PRME_count,row.names = 1)

PRME<-createPao(data=PRME_count,unitcov=hab,survcov=obs)

is.pao(PRME)

names(PRME)
class(PRME)

PRME$unitcov
PRME$survcov

mod1_PRME<-occMod(model=list(psi~1,p~1),data=PRME,type="so")
mod2_PRME<-occMod(model=list(psi~Lat,p~1),data=PRME,type="so")
mod3_PRME<-occMod(model=list(psi~Long,p~1),data=PRME,type="so")
mod4_PRME<-occMod(model=list(psi~Lat+Long,p~1),data=PRME,type="so")
mod5_PRME<-occMod(model=list(psi~Hab,p~1),data=PRME,type="so")
mod6_PRME<-occMod(model=list(psi~Hab+Depth,p~1),data=PRME,type="so")
mod7_PRME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PRME,type="so")
mod8_PRME<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PRME,type="so")
mod9_PRME<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PRME,type="so")
mod10_PRME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PRME,type="so")
mod11_PRME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PRME,type="so")
mod12_PRME<-occMod(model=list(psi~1,p~Effort),data=PRME,type="so")
mod13_PRME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PRME,type="so")
mod14_PRME<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PRME,type="so")
mod15_PRME<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PRME,type="so")
mod16_PRME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PRME,type="so")
mod17_PRME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PRME,type="so")
mod18_PRME<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PRME,type="so")
mod19_PRME<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PRME,type="so")
mod20_PRME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PRME,type="so")

PRME_models<-list(mod1_PRME,mod2_PRME,mod3_PRME,mod4_PRME,mod5_PRME,mod6_PRME,mod7_PRME,mod8_PRME,mod9_PRME,mod10_PRME,mod11_PRME,mod12_PRME,mod13_PRME,mod14_PRME,mod15_PRME,mod16_PRME,mod17_PRME,mod18_PRME,mod19_PRME,mod20_PRME)
PRME_results<-createAicTable(PRME_models)
summary(PRME_results)
capture.output(PRME_results,file="nwhi_PRME.txt")

write.table((PRME_results[["table"]]),file = "nwhi_PRME_AICTable.csv",sep = ",")

PRME.psi.ma<-modAvg(aic.tab=PRME_results,param="psi",index = 1:nrow(PRME_results$table),conf = 0.95,predict = F,global_nwhi)
PRME.p.ma<-modAvg(aic.tab=PRME_results,param="p",index = 1:nrow(PRME_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PRME.psi.ma,file="nwhi_PRME_psi.csv",sep=",")
write.table(PRME.p.ma,file="nwhi_PRME_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PSBI")
getwd()

PSBI_count<-read.csv("PSBI_count.csv")

PSBI_count<-data.frame(PSBI_count,row.names = 1)

PSBI<-createPao(data=PSBI_count,unitcov=hab,survcov=obs)

is.pao(PSBI)

names(PSBI)
class(PSBI)

PSBI$unitcov
PSBI$survcov

mod1_PSBI<-occMod(model=list(psi~1,p~1),data=PSBI,type="so")
mod2_PSBI<-occMod(model=list(psi~Lat,p~1),data=PSBI,type="so")
mod3_PSBI<-occMod(model=list(psi~Long,p~1),data=PSBI,type="so")
mod4_PSBI<-occMod(model=list(psi~Lat+Long,p~1),data=PSBI,type="so")
mod5_PSBI<-occMod(model=list(psi~Hab,p~1),data=PSBI,type="so")
mod6_PSBI<-occMod(model=list(psi~Hab+Depth,p~1),data=PSBI,type="so")
mod7_PSBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PSBI,type="so")
mod8_PSBI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PSBI,type="so")
mod9_PSBI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PSBI,type="so")
mod10_PSBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSBI,type="so")
mod11_PSBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSBI,type="so")
mod12_PSBI<-occMod(model=list(psi~1,p~Effort),data=PSBI,type="so")
mod13_PSBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSBI,type="so")
mod14_PSBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PSBI,type="so")
mod15_PSBI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PSBI,type="so")
mod16_PSBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSBI,type="so")
mod17_PSBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PSBI,type="so")
mod18_PSBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSBI,type="so")
mod19_PSBI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSBI,type="so")
mod20_PSBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PSBI,type="so")

PSBI_models<-list(mod1_PSBI,mod2_PSBI,mod3_PSBI,mod4_PSBI,mod5_PSBI,mod6_PSBI,mod7_PSBI,mod8_PSBI,mod9_PSBI,mod10_PSBI,mod11_PSBI,mod12_PSBI,mod13_PSBI,mod14_PSBI,mod15_PSBI,mod16_PSBI,mod17_PSBI,mod18_PSBI,mod19_PSBI,mod20_PSBI)
PSBI_results<-createAicTable(PSBI_models)
summary(PSBI_results)
capture.output(PSBI_results,file="nwhi_PSBI.txt")

write.table((PSBI_results[["table"]]),file = "nwhi_PSBI_AICTable.csv",sep = ",")

PSBI.psi.ma<-modAvg(aic.tab=PSBI_results,param="psi",index = 1:nrow(PSBI_results$table),conf = 0.95,predict = F,global_nwhi)
PSBI.p.ma<-modAvg(aic.tab=PSBI_results,param="p",index = 1:nrow(PSBI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PSBI.psi.ma,file="nwhi_PSBI_psi.csv",sep=",")
write.table(PSBI.p.ma,file="nwhi_PSBI_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PSCE")
getwd()

PSCE_count<-read.csv("PSCE_count.csv")

PSCE_count<-data.frame(PSCE_count,row.names = 1)

PSCE<-createPao(data=PSCE_count,unitcov=hab,survcov=obs)

is.pao(PSCE)

names(PSCE)
class(PSCE)

PSCE$unitcov
PSCE$survcov

mod1_PSCE<-occMod(model=list(psi~1,p~1),data=PSCE,type="so")
mod2_PSCE<-occMod(model=list(psi~Lat,p~1),data=PSCE,type="so")
mod3_PSCE<-occMod(model=list(psi~Long,p~1),data=PSCE,type="so")
mod4_PSCE<-occMod(model=list(psi~Lat+Long,p~1),data=PSCE,type="so")
mod5_PSCE<-occMod(model=list(psi~Hab,p~1),data=PSCE,type="so")
mod6_PSCE<-occMod(model=list(psi~Hab+Depth,p~1),data=PSCE,type="so")
mod7_PSCE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PSCE,type="so")
mod8_PSCE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PSCE,type="so")
mod9_PSCE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PSCE,type="so")
mod10_PSCE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSCE,type="so")
mod11_PSCE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSCE,type="so")
mod12_PSCE<-occMod(model=list(psi~1,p~Effort),data=PSCE,type="so")
mod13_PSCE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSCE,type="so")
mod14_PSCE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PSCE,type="so")
mod15_PSCE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PSCE,type="so")
mod16_PSCE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSCE,type="so")
mod17_PSCE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PSCE,type="so")
mod18_PSCE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSCE,type="so")
mod19_PSCE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSCE,type="so")
mod20_PSCE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PSCE,type="so")

PSCE_models<-list(mod1_PSCE,mod2_PSCE,mod3_PSCE,mod4_PSCE,mod5_PSCE,mod6_PSCE,mod7_PSCE,mod8_PSCE,mod9_PSCE,mod10_PSCE,mod11_PSCE,mod12_PSCE,mod13_PSCE,mod14_PSCE,mod15_PSCE,mod16_PSCE,mod17_PSCE,mod18_PSCE,mod19_PSCE,mod20_PSCE)
PSCE_results<-createAicTable(PSCE_models)
summary(PSCE_results)
capture.output(PSCE_results,file="nwhi_PSCE.txt")

write.table((PSCE_results[["table"]]),file = "nwhi_PSCE_AICTable.csv",sep = ",")

PSCE.psi.ma<-modAvg(aic.tab=PSCE_results,param="psi",index = 1:nrow(PSCE_results$table),conf = 0.95,predict = F,global_nwhi)
PSCE.p.ma<-modAvg(aic.tab=PSCE_results,param="p",index = 1:nrow(PSCE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PSCE.psi.ma,file="nwhi_PSCE_psi.csv",sep=",")
write.table(PSCE.p.ma,file="nwhi_PSCE_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PSDE")
getwd()

PSDE_count<-read.csv("PSDE_count.csv")

PSDE_count<-data.frame(PSDE_count,row.names = 1)

PSDE<-createPao(data=PSDE_count,unitcov=hab,survcov=obs)

is.pao(PSDE)

names(PSDE)
class(PSDE)

PSDE$unitcov
PSDE$survcov

mod1_PSDE<-occMod(model=list(psi~1,p~1),data=PSDE,type="so")
mod2_PSDE<-occMod(model=list(psi~Lat,p~1),data=PSDE,type="so")
mod3_PSDE<-occMod(model=list(psi~Long,p~1),data=PSDE,type="so")
mod4_PSDE<-occMod(model=list(psi~Lat+Long,p~1),data=PSDE,type="so")
mod5_PSDE<-occMod(model=list(psi~Hab,p~1),data=PSDE,type="so")
mod6_PSDE<-occMod(model=list(psi~Hab+Depth,p~1),data=PSDE,type="so")
mod7_PSDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PSDE,type="so")
mod8_PSDE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PSDE,type="so")
mod9_PSDE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PSDE,type="so")
mod10_PSDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSDE,type="so")
mod11_PSDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSDE,type="so")
mod12_PSDE<-occMod(model=list(psi~1,p~Effort),data=PSDE,type="so")
mod13_PSDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSDE,type="so")
mod14_PSDE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PSDE,type="so")
mod15_PSDE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PSDE,type="so")
mod16_PSDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSDE,type="so")
mod17_PSDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PSDE,type="so")
mod18_PSDE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSDE,type="so")
mod19_PSDE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSDE,type="so")
mod20_PSDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PSDE,type="so")

PSDE_models<-list(mod1_PSDE,mod2_PSDE,mod3_PSDE,mod4_PSDE,mod5_PSDE,mod6_PSDE,mod7_PSDE,mod8_PSDE,mod9_PSDE,mod10_PSDE,mod11_PSDE,mod12_PSDE,mod13_PSDE,mod14_PSDE,mod15_PSDE,mod16_PSDE,mod17_PSDE,mod18_PSDE,mod19_PSDE,mod20_PSDE)
PSDE_results<-createAicTable(PSDE_models)
summary(PSDE_results)
capture.output(PSDE_results,file="nwhi_PSDE.txt")

write.table((PSDE_results[["table"]]),file = "nwhi_PSDE_AICTable.csv",sep = ",")

PSDE.psi.ma<-modAvg(aic.tab=PSDE_results,param="psi",index = 1:nrow(PSDE_results$table),conf = 0.95,predict = F,global_nwhi)
PSDE.p.ma<-modAvg(aic.tab=PSDE_results,param="p",index = 1:nrow(PSDE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PSDE.psi.ma,file="nwhi_PSDE_psi.csv",sep=",")
write.table(PSDE.p.ma,file="nwhi_PSDE_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PSEV")
getwd()

PSEV_count<-read.csv("PSEV_count.csv")

PSEV_count<-data.frame(PSEV_count,row.names = 1)

PSEV<-createPao(data=PSEV_count,unitcov=hab,survcov=obs)

is.pao(PSEV)

names(PSEV)
class(PSEV)

PSEV$unitcov
PSEV$survcov

mod1_PSEV<-occMod(model=list(psi~1,p~1),data=PSEV,type="so")
mod2_PSEV<-occMod(model=list(psi~Lat,p~1),data=PSEV,type="so")
mod3_PSEV<-occMod(model=list(psi~Long,p~1),data=PSEV,type="so")
mod4_PSEV<-occMod(model=list(psi~Lat+Long,p~1),data=PSEV,type="so")
mod5_PSEV<-occMod(model=list(psi~Hab,p~1),data=PSEV,type="so")
mod6_PSEV<-occMod(model=list(psi~Hab+Depth,p~1),data=PSEV,type="so")
mod7_PSEV<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PSEV,type="so")
mod8_PSEV<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PSEV,type="so")
mod9_PSEV<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PSEV,type="so")
mod10_PSEV<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSEV,type="so")
mod11_PSEV<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSEV,type="so")
mod12_PSEV<-occMod(model=list(psi~1,p~Effort),data=PSEV,type="so")
mod13_PSEV<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSEV,type="so")
mod14_PSEV<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PSEV,type="so")
mod15_PSEV<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PSEV,type="so")
mod16_PSEV<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSEV,type="so")
mod17_PSEV<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PSEV,type="so")
mod18_PSEV<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSEV,type="so")
mod19_PSEV<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSEV,type="so")
mod20_PSEV<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PSEV,type="so")

PSEV_models<-list(mod1_PSEV,mod2_PSEV,mod3_PSEV,mod4_PSEV,mod5_PSEV,mod6_PSEV,mod7_PSEV,mod8_PSEV,mod9_PSEV,mod10_PSEV,mod11_PSEV,mod12_PSEV,mod13_PSEV,mod14_PSEV,mod15_PSEV,mod16_PSEV,mod17_PSEV,mod18_PSEV,mod19_PSEV,mod20_PSEV)
PSEV_results<-createAicTable(PSEV_models)
summary(PSEV_results)
capture.output(PSEV_results,file="nwhi_PSEV.txt")

write.table((PSEV_results[["table"]]),file = "nwhi_PSEV_AICTable.csv",sep = ",")

PSEV.psi.ma<-modAvg(aic.tab=PSEV_results,param="psi",index = 1:nrow(PSEV_results$table),conf = 0.95,predict = F,global_nwhi)
PSEV.p.ma<-modAvg(aic.tab=PSEV_results,param="p",index = 1:nrow(PSEV_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PSEV.psi.ma,file="nwhi_PSEV_psi.csv",sep=",")
write.table(PSEV.p.ma,file="nwhi_PSEV_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PSOC")
getwd()

PSOC_count<-read.csv("PSOC_count.csv")

PSOC_count<-data.frame(PSOC_count,row.names = 1)

PSOC<-createPao(data=PSOC_count,unitcov=hab,survcov=obs)

is.pao(PSOC)

names(PSOC)
class(PSOC)

PSOC$unitcov
PSOC$survcov

mod1_PSOC<-occMod(model=list(psi~1,p~1),data=PSOC,type="so")
mod2_PSOC<-occMod(model=list(psi~Lat,p~1),data=PSOC,type="so")
mod3_PSOC<-occMod(model=list(psi~Long,p~1),data=PSOC,type="so")
mod4_PSOC<-occMod(model=list(psi~Lat+Long,p~1),data=PSOC,type="so")
mod5_PSOC<-occMod(model=list(psi~Hab,p~1),data=PSOC,type="so")
mod6_PSOC<-occMod(model=list(psi~Hab+Depth,p~1),data=PSOC,type="so")
mod7_PSOC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PSOC,type="so")
mod8_PSOC<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PSOC,type="so")
mod9_PSOC<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PSOC,type="so")
mod10_PSOC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSOC,type="so")
mod11_PSOC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSOC,type="so")
mod12_PSOC<-occMod(model=list(psi~1,p~Effort),data=PSOC,type="so")
mod13_PSOC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSOC,type="so")
mod14_PSOC<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PSOC,type="so")
mod15_PSOC<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PSOC,type="so")
mod16_PSOC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSOC,type="so")
mod17_PSOC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PSOC,type="so")
mod18_PSOC<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSOC,type="so")
mod19_PSOC<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSOC,type="so")
mod20_PSOC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PSOC,type="so")

PSOC_models<-list(mod1_PSOC,mod2_PSOC,mod3_PSOC,mod4_PSOC,mod5_PSOC,mod6_PSOC,mod7_PSOC,mod8_PSOC,mod9_PSOC,mod10_PSOC,mod11_PSOC,mod12_PSOC,mod13_PSOC,mod14_PSOC,mod15_PSOC,mod16_PSOC,mod17_PSOC,mod18_PSOC,mod19_PSOC,mod20_PSOC)
PSOC_results<-createAicTable(PSOC_models)
summary(PSOC_results)
capture.output(PSOC_results,file="nwhi_PSOC.txt")

write.table((PSOC_results[["table"]]),file = "nwhi_PSOC_AICTable.csv",sep = ",")

PSOC.psi.ma<-modAvg(aic.tab=PSOC_results,param="psi",index = 1:nrow(PSOC_results$table),conf = 0.95,predict = F,global_nwhi)
PSOC.p.ma<-modAvg(aic.tab=PSOC_results,param="p",index = 1:nrow(PSOC_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PSOC.psi.ma,file="nwhi_PSOC_psi.csv",sep=",")
write.table(PSOC.p.ma,file="nwhi_PSOC_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PSTE")
getwd()

PSTE_count<-read.csv("PSTE_count.csv")

PSTE_count<-data.frame(PSTE_count,row.names = 1)

PSTE<-createPao(data=PSTE_count,unitcov=hab,survcov=obs)

is.pao(PSTE)

names(PSTE)
class(PSTE)

PSTE$unitcov
PSTE$survcov

mod1_PSTE<-occMod(model=list(psi~1,p~1),data=PSTE,type="so")
mod2_PSTE<-occMod(model=list(psi~Lat,p~1),data=PSTE,type="so")
mod3_PSTE<-occMod(model=list(psi~Long,p~1),data=PSTE,type="so")
mod4_PSTE<-occMod(model=list(psi~Lat+Long,p~1),data=PSTE,type="so")
mod5_PSTE<-occMod(model=list(psi~Hab,p~1),data=PSTE,type="so")
mod6_PSTE<-occMod(model=list(psi~Hab+Depth,p~1),data=PSTE,type="so")
mod7_PSTE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PSTE,type="so")
mod8_PSTE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PSTE,type="so")
mod9_PSTE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PSTE,type="so")
mod10_PSTE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSTE,type="so")
mod11_PSTE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSTE,type="so")
mod12_PSTE<-occMod(model=list(psi~1,p~Effort),data=PSTE,type="so")
mod13_PSTE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSTE,type="so")
mod14_PSTE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PSTE,type="so")
mod15_PSTE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PSTE,type="so")
mod16_PSTE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSTE,type="so")
mod17_PSTE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PSTE,type="so")
mod18_PSTE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSTE,type="so")
mod19_PSTE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSTE,type="so")
mod20_PSTE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PSTE,type="so")

PSTE_models<-list(mod1_PSTE,mod2_PSTE,mod3_PSTE,mod4_PSTE,mod5_PSTE,mod6_PSTE,mod7_PSTE,mod8_PSTE,mod9_PSTE,mod10_PSTE,mod11_PSTE,mod12_PSTE,mod13_PSTE,mod14_PSTE,mod15_PSTE,mod16_PSTE,mod17_PSTE,mod18_PSTE,mod19_PSTE,mod20_PSTE)
PSTE_results<-createAicTable(PSTE_models)
summary(PSTE_results)
capture.output(PSTE_results,file="nwhi_PSTE.txt")

write.table((PSTE_results[["table"]]),file = "nwhi_PSTE_AICTable.csv",sep = ",")

PSTE.psi.ma<-modAvg(aic.tab=PSTE_results,param="psi",index = 1:nrow(PSTE_results$table),conf = 0.95,predict = F,global_nwhi)
PSTE.p.ma<-modAvg(aic.tab=PSTE_results,param="p",index = 1:nrow(PSTE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PSTE.psi.ma,file="nwhi_PSTE_psi.csv",sep=",")
write.table(PSTE.p.ma,file="nwhi_PSTE_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PSTH")
getwd()

PSTH_count<-read.csv("PSTH_count.csv")

PSTH_count<-data.frame(PSTH_count,row.names = 1)

PSTH<-createPao(data=PSTH_count,unitcov=hab,survcov=obs)

is.pao(PSTH)

names(PSTH)
class(PSTH)

PSTH$unitcov
PSTH$survcov

mod1_PSTH<-occMod(model=list(psi~1,p~1),data=PSTH,type="so")
mod2_PSTH<-occMod(model=list(psi~Lat,p~1),data=PSTH,type="so")
mod3_PSTH<-occMod(model=list(psi~Long,p~1),data=PSTH,type="so")
mod4_PSTH<-occMod(model=list(psi~Lat+Long,p~1),data=PSTH,type="so")
mod5_PSTH<-occMod(model=list(psi~Hab,p~1),data=PSTH,type="so")
mod6_PSTH<-occMod(model=list(psi~Hab+Depth,p~1),data=PSTH,type="so")
mod7_PSTH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PSTH,type="so")
mod8_PSTH<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PSTH,type="so")
mod9_PSTH<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PSTH,type="so")
mod10_PSTH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSTH,type="so")
mod11_PSTH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSTH,type="so")
mod12_PSTH<-occMod(model=list(psi~1,p~Effort),data=PSTH,type="so")
mod13_PSTH<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSTH,type="so")
mod14_PSTH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PSTH,type="so")
mod15_PSTH<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PSTH,type="so")
mod16_PSTH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PSTH,type="so")
mod17_PSTH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PSTH,type="so")
mod18_PSTH<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PSTH,type="so")
mod19_PSTH<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PSTH,type="so")
mod20_PSTH<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PSTH,type="so")

PSTH_models<-list(mod1_PSTH,mod2_PSTH,mod3_PSTH,mod4_PSTH,mod5_PSTH,mod6_PSTH,mod7_PSTH,mod8_PSTH,mod9_PSTH,mod10_PSTH,mod11_PSTH,mod12_PSTH,mod13_PSTH,mod14_PSTH,mod15_PSTH,mod16_PSTH,mod17_PSTH,mod18_PSTH,mod19_PSTH,mod20_PSTH)
PSTH_results<-createAicTable(PSTH_models)
summary(PSTH_results)
capture.output(PSTH_results,file="nwhi_PSTH.txt")

write.table((PSTH_results[["table"]]),file = "nwhi_PSTH_AICTable.csv",sep = ",")

PSTH.psi.ma<-modAvg(aic.tab=PSTH_results,param="psi",index = 1:nrow(PSTH_results$table),conf = 0.95,predict = F,global_nwhi)
PSTH.p.ma<-modAvg(aic.tab=PSTH_results,param="p",index = 1:nrow(PSTH_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PSTH.psi.ma,file="nwhi_PSTH_psi.csv",sep=",")
write.table(PSTH.p.ma,file="nwhi_PSTH_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PTHE")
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
capture.output(pthe_results,file="nwhi_pthe.txt")

write.table((pthe_results[["table"]]),file = "nwhi_pthe_AICTable.csv",sep = ",")

pthe.psi.ma<-modAvg(aic.tab=pthe_results,param="psi",index = 1:nrow(pthe_results$table),conf = 0.95,predict = F,global_nwhi)
pthe.p.ma<-modAvg(aic.tab=pthe_results,param="p",index = 1:nrow(pthe_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(pthe.psi.ma,file="nwhi_pthe_psi.csv",sep=",")
write.table(pthe.p.ma,file="nwhi_pthe_p.csv",sep=",")


##################################################################################################################
setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/PTSP")
getwd()

PTSP_count<-read.csv("PTSP_count.csv")

PTSP_count<-data.frame(PTSP_count,row.names = 1)

PTSP<-createPao(data=PTSP_count,unitcov=hab,survcov=obs)

is.pao(PTSP)

names(PTSP)
class(PTSP)

PTSP$unitcov
PTSP$survcov

mod1_PTSP<-occMod(model=list(psi~1,p~1),data=PTSP,type="so")
mod2_PTSP<-occMod(model=list(psi~Lat,p~1),data=PTSP,type="so")
mod3_PTSP<-occMod(model=list(psi~Long,p~1),data=PTSP,type="so")
mod4_PTSP<-occMod(model=list(psi~Lat+Long,p~1),data=PTSP,type="so")
mod5_PTSP<-occMod(model=list(psi~Hab,p~1),data=PTSP,type="so")
mod6_PTSP<-occMod(model=list(psi~Hab+Depth,p~1),data=PTSP,type="so")
mod7_PTSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=PTSP,type="so")
mod8_PTSP<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=PTSP,type="so")
mod9_PTSP<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=PTSP,type="so")
mod10_PTSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PTSP,type="so")
mod11_PTSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PTSP,type="so")
mod12_PTSP<-occMod(model=list(psi~1,p~Effort),data=PTSP,type="so")
mod13_PTSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PTSP,type="so")
mod14_PTSP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=PTSP,type="so")
mod15_PTSP<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=PTSP,type="so")
mod16_PTSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=PTSP,type="so")
mod17_PTSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=PTSP,type="so")
mod18_PTSP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=PTSP,type="so")
mod19_PTSP<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=PTSP,type="so")
mod20_PTSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=PTSP,type="so")

PTSP_models<-list(mod1_PTSP,mod2_PTSP,mod3_PTSP,mod4_PTSP,mod5_PTSP,mod6_PTSP,mod7_PTSP,mod8_PTSP,mod9_PTSP,mod10_PTSP,mod11_PTSP,mod12_PTSP,mod13_PTSP,mod14_PTSP,mod15_PTSP,mod16_PTSP,mod17_PTSP,mod18_PTSP,mod19_PTSP,mod20_PTSP)
PTSP_results<-createAicTable(PTSP_models)
summary(PTSP_results)
capture.output(PTSP_results,file="nwhi_PTSP.txt")

write.table((PTSP_results[["table"]]),file = "nwhi_PTSP_AICTable.csv",sep = ",")

PTSP.psi.ma<-modAvg(aic.tab=PTSP_results,param="psi",index = 1:nrow(PTSP_results$table),conf = 0.95,predict = F,global_nwhi)
PTSP.p.ma<-modAvg(aic.tab=PTSP_results,param="p",index = 1:nrow(PTSP_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(PTSP.psi.ma,file="nwhi_PTSP_psi.csv",sep=",")
write.table(PTSP.p.ma,file="nwhi_PTSP_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/RHAC")
getwd()

RHAC_count<-read.csv("RHAC_count.csv")

RHAC_count<-data.frame(RHAC_count,row.names = 1)

RHAC<-createPao(data=RHAC_count,unitcov=hab,survcov=obs)

is.pao(RHAC)

names(RHAC)
class(RHAC)

RHAC$unitcov
RHAC$survcov

mod1_RHAC<-occMod(model=list(psi~1,p~1),data=RHAC,type="so")
mod2_RHAC<-occMod(model=list(psi~Lat,p~1),data=RHAC,type="so")
mod3_RHAC<-occMod(model=list(psi~Long,p~1),data=RHAC,type="so")
mod4_RHAC<-occMod(model=list(psi~Lat+Long,p~1),data=RHAC,type="so")
mod5_RHAC<-occMod(model=list(psi~Hab,p~1),data=RHAC,type="so")
mod6_RHAC<-occMod(model=list(psi~Hab+Depth,p~1),data=RHAC,type="so")
mod7_RHAC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=RHAC,type="so")
mod8_RHAC<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=RHAC,type="so")
mod9_RHAC<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=RHAC,type="so")
mod10_RHAC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=RHAC,type="so")
mod11_RHAC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=RHAC,type="so")
mod12_RHAC<-occMod(model=list(psi~1,p~Effort),data=RHAC,type="so")
mod13_RHAC<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=RHAC,type="so")
mod14_RHAC<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=RHAC,type="so")
mod15_RHAC<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=RHAC,type="so")
mod16_RHAC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=RHAC,type="so")
mod17_RHAC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=RHAC,type="so")
mod18_RHAC<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=RHAC,type="so")
mod19_RHAC<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=RHAC,type="so")
mod20_RHAC<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=RHAC,type="so")

RHAC_models<-list(mod1_RHAC,mod2_RHAC,mod3_RHAC,mod4_RHAC,mod5_RHAC,mod6_RHAC,mod7_RHAC,mod8_RHAC,mod9_RHAC,mod10_RHAC,mod11_RHAC,mod12_RHAC,mod13_RHAC,mod14_RHAC,mod15_RHAC,mod16_RHAC,mod17_RHAC,mod18_RHAC,mod19_RHAC,mod20_RHAC)
RHAC_results<-createAicTable(RHAC_models)
summary(RHAC_results)
capture.output(RHAC_results,file="nwhi_RHAC.txt")

write.table((RHAC_results[["table"]]),file = "nwhi_RHAC_AICTable.csv",sep = ",")

RHAC.psi.ma<-modAvg(aic.tab=RHAC_results,param="psi",index = 1:nrow(RHAC_results$table),conf = 0.95,predict = F,global_nwhi)
RHAC.p.ma<-modAvg(aic.tab=RHAC_results,param="p",index = 1:nrow(RHAC_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(RHAC.psi.ma,file="nwhi_RHAC_psi.csv",sep=",")
write.table(RHAC.p.ma,file="nwhi_RHAC_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/RHRE")
getwd()

RHRE_count<-read.csv("RHRE_count.csv")

RHRE_count<-data.frame(RHRE_count,row.names = 1)

RHRE<-createPao(data=RHRE_count,unitcov=hab,survcov=obs)

is.pao(RHRE)

names(RHRE)
class(RHRE)

RHRE$unitcov
RHRE$survcov

mod1_RHRE<-occMod(model=list(psi~1,p~1),data=RHRE,type="so")
mod2_RHRE<-occMod(model=list(psi~Lat,p~1),data=RHRE,type="so")
mod3_RHRE<-occMod(model=list(psi~Long,p~1),data=RHRE,type="so")
mod4_RHRE<-occMod(model=list(psi~Lat+Long,p~1),data=RHRE,type="so")
mod5_RHRE<-occMod(model=list(psi~Hab,p~1),data=RHRE,type="so")
mod6_RHRE<-occMod(model=list(psi~Hab+Depth,p~1),data=RHRE,type="so")
mod7_RHRE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=RHRE,type="so")
mod8_RHRE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=RHRE,type="so")
mod9_RHRE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=RHRE,type="so")
mod10_RHRE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=RHRE,type="so")
mod11_RHRE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=RHRE,type="so")
mod12_RHRE<-occMod(model=list(psi~1,p~Effort),data=RHRE,type="so")
mod13_RHRE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=RHRE,type="so")
mod14_RHRE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=RHRE,type="so")
mod15_RHRE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=RHRE,type="so")
mod16_RHRE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=RHRE,type="so")
mod17_RHRE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=RHRE,type="so")
mod18_RHRE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=RHRE,type="so")
mod19_RHRE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=RHRE,type="so")
mod20_RHRE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=RHRE,type="so")

RHRE_models<-list(mod1_RHRE,mod2_RHRE,mod3_RHRE,mod4_RHRE,mod5_RHRE,mod6_RHRE,mod7_RHRE,mod8_RHRE,mod9_RHRE,mod10_RHRE,mod11_RHRE,mod12_RHRE,mod13_RHRE,mod14_RHRE,mod15_RHRE,mod16_RHRE,mod17_RHRE,mod18_RHRE,mod19_RHRE,mod20_RHRE)
RHRE_results<-createAicTable(RHRE_models)
summary(RHRE_results)
capture.output(RHRE_results,file="nwhi_RHRE.txt")

write.table((RHRE_results[["table"]]),file = "nwhi_RHRE_AICTable.csv",sep = ",")

RHRE.psi.ma<-modAvg(aic.tab=RHRE_results,param="psi",index = 1:nrow(RHRE_results$table),conf = 0.95,predict = F,global_nwhi)
RHRE.p.ma<-modAvg(aic.tab=RHRE_results,param="p",index = 1:nrow(RHRE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(RHRE.psi.ma,file="nwhi_RHRE_psi.csv",sep=",")
write.table(RHRE.p.ma,file="nwhi_RHRE_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SADI")
getwd()

SADI_count<-read.csv("SADI_count.csv")

SADI_count<-data.frame(SADI_count,row.names = 1)

SADI<-createPao(data=SADI_count,unitcov=hab,survcov=obs)

is.pao(SADI)

names(SADI)
class(SADI)

SADI$unitcov
SADI$survcov

mod1_SADI<-occMod(model=list(psi~1,p~1),data=SADI,type="so")
mod2_SADI<-occMod(model=list(psi~Lat,p~1),data=SADI,type="so")
mod3_SADI<-occMod(model=list(psi~Long,p~1),data=SADI,type="so")
mod4_SADI<-occMod(model=list(psi~Lat+Long,p~1),data=SADI,type="so")
mod5_SADI<-occMod(model=list(psi~Hab,p~1),data=SADI,type="so")
mod6_SADI<-occMod(model=list(psi~Hab+Depth,p~1),data=SADI,type="so")
mod7_SADI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SADI,type="so")
mod8_SADI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SADI,type="so")
mod9_SADI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SADI,type="so")
mod10_SADI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SADI,type="so")
mod11_SADI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SADI,type="so")
mod12_SADI<-occMod(model=list(psi~1,p~Effort),data=SADI,type="so")
mod13_SADI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SADI,type="so")
mod14_SADI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SADI,type="so")
mod15_SADI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SADI,type="so")
mod16_SADI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SADI,type="so")
mod17_SADI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SADI,type="so")
mod18_SADI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SADI,type="so")
mod19_SADI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SADI,type="so")
mod20_SADI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SADI,type="so")

SADI_models<-list(mod1_SADI,mod2_SADI,mod3_SADI,mod4_SADI,mod5_SADI,mod6_SADI,mod7_SADI,mod8_SADI,mod9_SADI,mod10_SADI,mod11_SADI,mod12_SADI,mod13_SADI,mod14_SADI,mod15_SADI,mod16_SADI,mod17_SADI,mod18_SADI,mod19_SADI,mod20_SADI)
SADI_results<-createAicTable(SADI_models)
summary(SADI_results)
capture.output(SADI_results,file="nwhi_SADI.txt")

write.table((SADI_results[["table"]]),file = "nwhi_SADI_AICTable.csv",sep = ",")

SADI.psi.ma<-modAvg(aic.tab=SADI_results,param="psi",index = 1:nrow(SADI_results$table),conf = 0.95,predict = F,global_nwhi)
SADI.p.ma<-modAvg(aic.tab=SADI_results,param="p",index = 1:nrow(SADI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SADI.psi.ma,file="nwhi_SADI_psi.csv",sep=",")
write.table(SADI.p.ma,file="nwhi_SADI_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SAEN")
getwd()

SAEN_count<-read.csv("SAEN_count.csv")

SAEN_count<-data.frame(SAEN_count,row.names = 1)

SAEN<-createPao(data=SAEN_count,unitcov=hab,survcov=obs)

is.pao(SAEN)

names(SAEN)
class(SAEN)

SAEN$unitcov
SAEN$survcov

mod1_SAEN<-occMod(model=list(psi~1,p~1),data=SAEN,type="so")
mod2_SAEN<-occMod(model=list(psi~Lat,p~1),data=SAEN,type="so")
mod3_SAEN<-occMod(model=list(psi~Long,p~1),data=SAEN,type="so")
mod4_SAEN<-occMod(model=list(psi~Lat+Long,p~1),data=SAEN,type="so")
mod5_SAEN<-occMod(model=list(psi~Hab,p~1),data=SAEN,type="so")
mod6_SAEN<-occMod(model=list(psi~Hab+Depth,p~1),data=SAEN,type="so")
mod7_SAEN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SAEN,type="so")
mod8_SAEN<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SAEN,type="so")
mod9_SAEN<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SAEN,type="so")
mod10_SAEN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SAEN,type="so")
mod11_SAEN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SAEN,type="so")
mod12_SAEN<-occMod(model=list(psi~1,p~Effort),data=SAEN,type="so")
mod13_SAEN<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SAEN,type="so")
mod14_SAEN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SAEN,type="so")
mod15_SAEN<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SAEN,type="so")
mod16_SAEN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SAEN,type="so")
mod17_SAEN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SAEN,type="so")
mod18_SAEN<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SAEN,type="so")
mod19_SAEN<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SAEN,type="so")
mod20_SAEN<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SAEN,type="so")

SAEN_models<-list(mod1_SAEN,mod2_SAEN,mod3_SAEN,mod4_SAEN,mod5_SAEN,mod6_SAEN,mod7_SAEN,mod8_SAEN,mod9_SAEN,mod10_SAEN,mod11_SAEN,mod12_SAEN,mod13_SAEN,mod14_SAEN,mod15_SAEN,mod16_SAEN,mod17_SAEN,mod18_SAEN,mod19_SAEN,mod20_SAEN)
SAEN_results<-createAicTable(SAEN_models)
summary(SAEN_results)
capture.output(SAEN_results,file="nwhi_SAEN.txt")

write.table((SAEN_results[["table"]]),file = "nwhi_SAEN_AICTable.csv",sep = ",")

SAEN.psi.ma<-modAvg(aic.tab=SAEN_results,param="psi",index = 1:nrow(SAEN_results$table),conf = 0.95,predict = F,global_nwhi)
SAEN.p.ma<-modAvg(aic.tab=SAEN_results,param="p",index = 1:nrow(SAEN_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SAEN.psi.ma,file="nwhi_SAEN_psi.csv",sep=",")
write.table(SAEN.p.ma,file="nwhi_SAEN_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SAGR")
getwd()

SAGR_count<-read.csv("SAGR_count.csv")

SAGR_count<-data.frame(SAGR_count,row.names = 1)

SAGR<-createPao(data=SAGR_count,unitcov=hab,survcov=obs)

is.pao(SAGR)

names(SAGR)
class(SAGR)

SAGR$unitcov
SAGR$survcov

mod1_SAGR<-occMod(model=list(psi~1,p~1),data=SAGR,type="so")
mod2_SAGR<-occMod(model=list(psi~Lat,p~1),data=SAGR,type="so")
mod3_SAGR<-occMod(model=list(psi~Long,p~1),data=SAGR,type="so")
mod4_SAGR<-occMod(model=list(psi~Lat+Long,p~1),data=SAGR,type="so")
mod5_SAGR<-occMod(model=list(psi~Hab,p~1),data=SAGR,type="so")
mod6_SAGR<-occMod(model=list(psi~Hab+Depth,p~1),data=SAGR,type="so")
mod7_SAGR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SAGR,type="so")
mod8_SAGR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SAGR,type="so")
mod9_SAGR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SAGR,type="so")
mod10_SAGR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SAGR,type="so")
mod11_SAGR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SAGR,type="so")
mod12_SAGR<-occMod(model=list(psi~1,p~Effort),data=SAGR,type="so")
mod13_SAGR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SAGR,type="so")
mod14_SAGR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SAGR,type="so")
mod15_SAGR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SAGR,type="so")
mod16_SAGR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SAGR,type="so")
mod17_SAGR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SAGR,type="so")
mod18_SAGR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SAGR,type="so")
mod19_SAGR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SAGR,type="so")
mod20_SAGR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SAGR,type="so")

SAGR_models<-list(mod1_SAGR,mod2_SAGR,mod3_SAGR,mod4_SAGR,mod5_SAGR,mod6_SAGR,mod7_SAGR,mod8_SAGR,mod9_SAGR,mod10_SAGR,mod11_SAGR,mod12_SAGR,mod13_SAGR,mod14_SAGR,mod15_SAGR,mod16_SAGR,mod17_SAGR,mod18_SAGR,mod19_SAGR,mod20_SAGR)
SAGR_results<-createAicTable(SAGR_models)
summary(SAGR_results)
capture.output(SAGR_results,file="nwhi_SAGR.txt")

write.table((SAGR_results[["table"]]),file = "nwhi_SAGR_AICTable.csv",sep = ",")

SAGR.psi.ma<-modAvg(aic.tab=SAGR_results,param="psi",index = 1:nrow(SAGR_results$table),conf = 0.95,predict = F,global_nwhi)
SAGR.p.ma<-modAvg(aic.tab=SAGR_results,param="p",index = 1:nrow(SAGR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SAGR.psi.ma,file="nwhi_SAGR_psi.csv",sep=",")
write.table(SAGR.p.ma,file="nwhi_SAGR_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SAPP")
getwd()

SAPP_count<-read.csv("SAPP_count.csv")

SAPP_count<-data.frame(SAPP_count,row.names = 1)

SAPP<-createPao(data=SAPP_count,unitcov=hab,survcov=obs)

is.pao(SAPP)

names(SAPP)
class(SAPP)

SAPP$unitcov
SAPP$survcov

mod1_SAPP<-occMod(model=list(psi~1,p~1),data=SAPP,type="so")
mod2_SAPP<-occMod(model=list(psi~Lat,p~1),data=SAPP,type="so")
mod3_SAPP<-occMod(model=list(psi~Long,p~1),data=SAPP,type="so")
mod4_SAPP<-occMod(model=list(psi~Lat+Long,p~1),data=SAPP,type="so")
mod5_SAPP<-occMod(model=list(psi~Hab,p~1),data=SAPP,type="so")
mod6_SAPP<-occMod(model=list(psi~Hab+Depth,p~1),data=SAPP,type="so")
mod7_SAPP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SAPP,type="so")
mod8_SAPP<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SAPP,type="so")
mod9_SAPP<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SAPP,type="so")
mod10_SAPP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SAPP,type="so")
mod11_SAPP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SAPP,type="so")
mod12_SAPP<-occMod(model=list(psi~1,p~Effort),data=SAPP,type="so")
mod13_SAPP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SAPP,type="so")
mod14_SAPP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SAPP,type="so")
mod15_SAPP<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SAPP,type="so")
mod16_SAPP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SAPP,type="so")
mod17_SAPP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SAPP,type="so")
mod18_SAPP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SAPP,type="so")
mod19_SAPP<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SAPP,type="so")
mod20_SAPP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SAPP,type="so")

SAPP_models<-list(mod1_SAPP,mod2_SAPP,mod3_SAPP,mod4_SAPP,mod5_SAPP,mod6_SAPP,mod7_SAPP,mod8_SAPP,mod9_SAPP,mod10_SAPP,mod11_SAPP,mod12_SAPP,mod13_SAPP,mod14_SAPP,mod15_SAPP,mod16_SAPP,mod17_SAPP,mod18_SAPP,mod19_SAPP,mod20_SAPP)
SAPP_results<-createAicTable(SAPP_models)
summary(SAPP_results)
capture.output(SAPP_results,file="nwhi_SAPP.txt")

write.table((SAPP_results[["table"]]),file = "nwhi_SAPP_AICTable.csv",sep = ",")

SAPP.psi.ma<-modAvg(aic.tab=SAPP_results,param="psi",index = 1:nrow(SAPP_results$table),conf = 0.95,predict = F,global_nwhi)
SAPP.p.ma<-modAvg(aic.tab=SAPP_results,param="p",index = 1:nrow(SAPP_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SAPP.psi.ma,file="nwhi_SAPP_psi.csv",sep=",")
write.table(SAPP.p.ma,file="nwhi_SAPP_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SASP")
getwd()

SASP_count<-read.csv("SASP_count.csv")

SASP_count<-data.frame(SASP_count,row.names = 1)

SASP<-createPao(data=SASP_count,unitcov=hab,survcov=obs)

is.pao(SASP)

names(SASP)
class(SASP)

SASP$unitcov
SASP$survcov

mod1_SASP<-occMod(model=list(psi~1,p~1),data=SASP,type="so")
mod2_SASP<-occMod(model=list(psi~Lat,p~1),data=SASP,type="so")
mod3_SASP<-occMod(model=list(psi~Long,p~1),data=SASP,type="so")
mod4_SASP<-occMod(model=list(psi~Lat+Long,p~1),data=SASP,type="so")
mod5_SASP<-occMod(model=list(psi~Hab,p~1),data=SASP,type="so")
mod6_SASP<-occMod(model=list(psi~Hab+Depth,p~1),data=SASP,type="so")
mod7_SASP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SASP,type="so")
mod8_SASP<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SASP,type="so")
mod9_SASP<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SASP,type="so")
mod10_SASP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SASP,type="so")
mod11_SASP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SASP,type="so")
mod12_SASP<-occMod(model=list(psi~1,p~Effort),data=SASP,type="so")
mod13_SASP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SASP,type="so")
mod14_SASP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SASP,type="so")
mod15_SASP<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SASP,type="so")
mod16_SASP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SASP,type="so")
mod17_SASP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SASP,type="so")
mod18_SASP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SASP,type="so")
mod19_SASP<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SASP,type="so")
mod20_SASP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SASP,type="so")

SASP_models<-list(mod1_SASP,mod2_SASP,mod3_SASP,mod4_SASP,mod5_SASP,mod6_SASP,mod7_SASP,mod8_SASP,mod9_SASP,mod10_SASP,mod11_SASP,mod12_SASP,mod13_SASP,mod14_SASP,mod15_SASP,mod16_SASP,mod17_SASP,mod18_SASP,mod19_SASP,mod20_SASP)
SASP_results<-createAicTable(SASP_models)
summary(SASP_results)
capture.output(SASP_results,file="nwhi_SASP.txt")

write.table((SASP_results[["table"]]),file = "nwhi_SASP_AICTable.csv",sep = ",")

SASP.psi.ma<-modAvg(aic.tab=SASP_results,param="psi",index = 1:nrow(SASP_results$table),conf = 0.95,predict = F,global_nwhi)
SASP.p.ma<-modAvg(aic.tab=SASP_results,param="p",index = 1:nrow(SASP_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SASP.psi.ma,file="nwhi_SASP_psi.csv",sep=",")
write.table(SASP.p.ma,file="nwhi_SASP_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SATI")
getwd()

SATI_count<-read.csv("SATI_count.csv")

SATI_count<-data.frame(SATI_count,row.names = 1)

SATI<-createPao(data=SATI_count,unitcov=hab,survcov=obs)

is.pao(SATI)

names(SATI)
class(SATI)

SATI$unitcov
SATI$survcov

mod1_SATI<-occMod(model=list(psi~1,p~1),data=SATI,type="so")
mod2_SATI<-occMod(model=list(psi~Lat,p~1),data=SATI,type="so")
mod3_SATI<-occMod(model=list(psi~Long,p~1),data=SATI,type="so")
mod4_SATI<-occMod(model=list(psi~Lat+Long,p~1),data=SATI,type="so")
mod5_SATI<-occMod(model=list(psi~Hab,p~1),data=SATI,type="so")
mod6_SATI<-occMod(model=list(psi~Hab+Depth,p~1),data=SATI,type="so")
mod7_SATI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SATI,type="so")
mod8_SATI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SATI,type="so")
mod9_SATI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SATI,type="so")
mod10_SATI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SATI,type="so")
mod11_SATI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SATI,type="so")
mod12_SATI<-occMod(model=list(psi~1,p~Effort),data=SATI,type="so")
mod13_SATI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SATI,type="so")
mod14_SATI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SATI,type="so")
mod15_SATI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SATI,type="so")
mod16_SATI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SATI,type="so")
mod17_SATI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SATI,type="so")
mod18_SATI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SATI,type="so")
mod19_SATI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SATI,type="so")
mod20_SATI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SATI,type="so")

SATI_models<-list(mod1_SATI,mod2_SATI,mod3_SATI,mod4_SATI,mod5_SATI,mod6_SATI,mod7_SATI,mod8_SATI,mod9_SATI,mod10_SATI,mod11_SATI,mod12_SATI,mod13_SATI,mod14_SATI,mod15_SATI,mod16_SATI,mod17_SATI,mod18_SATI,mod19_SATI,mod20_SATI)
SATI_results<-createAicTable(SATI_models)
summary(SATI_results)
capture.output(SATI_results,file="nwhi_SATI.txt")

write.table((SATI_results[["table"]]),file = "nwhi_SATI_AICTable.csv",sep = ",")

SATI.psi.ma<-modAvg(aic.tab=SATI_results,param="psi",index = 1:nrow(SATI_results$table),conf = 0.95,predict = F,global_nwhi)
SATI.p.ma<-modAvg(aic.tab=SATI_results,param="p",index = 1:nrow(SATI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SATI.psi.ma,file="nwhi_SATI_psi.csv",sep=",")
write.table(SATI.p.ma,file="nwhi_SATI_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SAXA")
getwd()

SAXA_count<-read.csv("SAXA_count.csv")

SAXA_count<-data.frame(SAXA_count,row.names = 1)

SAXA<-createPao(data=SAXA_count,unitcov=hab,survcov=obs)

is.pao(SAXA)

names(SAXA)
class(SAXA)

SAXA$unitcov
SAXA$survcov

mod1_SAXA<-occMod(model=list(psi~1,p~1),data=SAXA,type="so")
mod2_SAXA<-occMod(model=list(psi~Lat,p~1),data=SAXA,type="so")
mod3_SAXA<-occMod(model=list(psi~Long,p~1),data=SAXA,type="so")
mod4_SAXA<-occMod(model=list(psi~Lat+Long,p~1),data=SAXA,type="so")
mod5_SAXA<-occMod(model=list(psi~Hab,p~1),data=SAXA,type="so")
mod6_SAXA<-occMod(model=list(psi~Hab+Depth,p~1),data=SAXA,type="so")
mod7_SAXA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SAXA,type="so")
mod8_SAXA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SAXA,type="so")
mod9_SAXA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SAXA,type="so")
mod10_SAXA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SAXA,type="so")
mod11_SAXA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SAXA,type="so")
mod12_SAXA<-occMod(model=list(psi~1,p~Effort),data=SAXA,type="so")
mod13_SAXA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SAXA,type="so")
mod14_SAXA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SAXA,type="so")
mod15_SAXA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SAXA,type="so")
mod16_SAXA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SAXA,type="so")
mod17_SAXA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SAXA,type="so")
mod18_SAXA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SAXA,type="so")
mod19_SAXA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SAXA,type="so")
mod20_SAXA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SAXA,type="so")

SAXA_models<-list(mod1_SAXA,mod2_SAXA,mod3_SAXA,mod4_SAXA,mod5_SAXA,mod6_SAXA,mod7_SAXA,mod8_SAXA,mod9_SAXA,mod10_SAXA,mod11_SAXA,mod12_SAXA,mod13_SAXA,mod14_SAXA,mod15_SAXA,mod16_SAXA,mod17_SAXA,mod18_SAXA,mod19_SAXA,mod20_SAXA)
SAXA_results<-createAicTable(SAXA_models)
summary(SAXA_results)
capture.output(SAXA_results,file="nwhi_SAXA.txt")

write.table((SAXA_results[["table"]]),file = "nwhi_SAXA_AICTable.csv",sep = ",")

SAXA.psi.ma<-modAvg(aic.tab=SAXA_results,param="psi",index = 1:nrow(SAXA_results$table),conf = 0.95,predict = F,global_nwhi)
SAXA.p.ma<-modAvg(aic.tab=SAXA_results,param="p",index = 1:nrow(SAXA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SAXA.psi.ma,file="nwhi_SAXA_psi.csv",sep=",")
write.table(SAXA.p.ma,file="nwhi_SAXA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SCCA")
getwd()

SCCA_count<-read.csv("SCCA_count.csv")

SCCA_count<-data.frame(SCCA_count,row.names = 1)

SCCA<-createPao(data=SCCA_count,unitcov=hab,survcov=obs)

is.pao(SCCA)

names(SCCA)
class(SCCA)

SCCA$unitcov
SCCA$survcov

mod1_SCCA<-occMod(model=list(psi~1,p~1),data=SCCA,type="so")
mod2_SCCA<-occMod(model=list(psi~Lat,p~1),data=SCCA,type="so")
mod3_SCCA<-occMod(model=list(psi~Long,p~1),data=SCCA,type="so")
mod4_SCCA<-occMod(model=list(psi~Lat+Long,p~1),data=SCCA,type="so")
mod5_SCCA<-occMod(model=list(psi~Hab,p~1),data=SCCA,type="so")
mod6_SCCA<-occMod(model=list(psi~Hab+Depth,p~1),data=SCCA,type="so")
mod7_SCCA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SCCA,type="so")
mod8_SCCA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SCCA,type="so")
mod9_SCCA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SCCA,type="so")
mod10_SCCA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCCA,type="so")
mod11_SCCA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCCA,type="so")
mod12_SCCA<-occMod(model=list(psi~1,p~Effort),data=SCCA,type="so")
mod13_SCCA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCCA,type="so")
mod14_SCCA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SCCA,type="so")
mod15_SCCA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SCCA,type="so")
mod16_SCCA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCCA,type="so")
mod17_SCCA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SCCA,type="so")
mod18_SCCA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCCA,type="so")
mod19_SCCA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCCA,type="so")
mod20_SCCA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SCCA,type="so")

SCCA_models<-list(mod1_SCCA,mod2_SCCA,mod3_SCCA,mod4_SCCA,mod5_SCCA,mod6_SCCA,mod7_SCCA,mod8_SCCA,mod9_SCCA,mod10_SCCA,mod11_SCCA,mod12_SCCA,mod13_SCCA,mod14_SCCA,mod15_SCCA,mod16_SCCA,mod17_SCCA,mod18_SCCA,mod19_SCCA,mod20_SCCA)
SCCA_results<-createAicTable(SCCA_models)
summary(SCCA_results)
capture.output(SCCA_results,file="nwhi_SCCA.txt")

write.table((SCCA_results[["table"]]),file = "nwhi_SCCA_AICTable.csv",sep = ",")

SCCA.psi.ma<-modAvg(aic.tab=SCCA_results,param="psi",index = 1:nrow(SCCA_results$table),conf = 0.95,predict = F,global_nwhi)
SCCA.p.ma<-modAvg(aic.tab=SCCA_results,param="p",index = 1:nrow(SCCA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SCCA.psi.ma,file="nwhi_SCCA_psi.csv",sep=",")
write.table(SCCA.p.ma,file="nwhi_SCCA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SCDI")
getwd()

SCDI_count<-read.csv("SCDI_count.csv")

SCDI_count<-data.frame(SCDI_count,row.names = 1)

SCDI<-createPao(data=SCDI_count,unitcov=hab,survcov=obs)

is.pao(SCDI)

names(SCDI)
class(SCDI)

SCDI$unitcov
SCDI$survcov

mod1_SCDI<-occMod(model=list(psi~1,p~1),data=SCDI,type="so")
mod2_SCDI<-occMod(model=list(psi~Lat,p~1),data=SCDI,type="so")
mod3_SCDI<-occMod(model=list(psi~Long,p~1),data=SCDI,type="so")
mod4_SCDI<-occMod(model=list(psi~Lat+Long,p~1),data=SCDI,type="so")
mod5_SCDI<-occMod(model=list(psi~Hab,p~1),data=SCDI,type="so")
mod6_SCDI<-occMod(model=list(psi~Hab+Depth,p~1),data=SCDI,type="so")
mod7_SCDI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SCDI,type="so")
mod8_SCDI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SCDI,type="so")
mod9_SCDI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SCDI,type="so")
mod10_SCDI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCDI,type="so")
mod11_SCDI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCDI,type="so")
mod12_SCDI<-occMod(model=list(psi~1,p~Effort),data=SCDI,type="so")
mod13_SCDI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCDI,type="so")
mod14_SCDI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SCDI,type="so")
mod15_SCDI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SCDI,type="so")
mod16_SCDI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCDI,type="so")
mod17_SCDI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SCDI,type="so")
mod18_SCDI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCDI,type="so")
mod19_SCDI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCDI,type="so")
mod20_SCDI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SCDI,type="so")

SCDI_models<-list(mod1_SCDI,mod2_SCDI,mod3_SCDI,mod4_SCDI,mod5_SCDI,mod6_SCDI,mod7_SCDI,mod8_SCDI,mod9_SCDI,mod10_SCDI,mod11_SCDI,mod12_SCDI,mod13_SCDI,mod14_SCDI,mod15_SCDI,mod16_SCDI,mod17_SCDI,mod18_SCDI,mod19_SCDI,mod20_SCDI)
SCDI_results<-createAicTable(SCDI_models)
summary(SCDI_results)
capture.output(SCDI_results,file="nwhi_SCDI.txt")

write.table((SCDI_results[["table"]]),file = "nwhi_SCDI_AICTable.csv",sep = ",")

SCDI.psi.ma<-modAvg(aic.tab=SCDI_results,param="psi",index = 1:nrow(SCDI_results$table),conf = 0.95,predict = F,global_nwhi)
SCDI.p.ma<-modAvg(aic.tab=SCDI_results,param="p",index = 1:nrow(SCDI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SCDI.psi.ma,file="nwhi_SCDI_psi.csv",sep=",")
write.table(SCDI.p.ma,file="nwhi_SCDI_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SCDU")
getwd()

SCDU_count<-read.csv("SCDU_count.csv")

SCDU_count<-data.frame(SCDU_count,row.names = 1)

SCDU<-createPao(data=SCDU_count,unitcov=hab,survcov=obs)

is.pao(SCDU)

names(SCDU)
class(SCDU)

SCDU$unitcov
SCDU$survcov

mod1_SCDU<-occMod(model=list(psi~1,p~1),data=SCDU,type="so")
mod2_SCDU<-occMod(model=list(psi~Lat,p~1),data=SCDU,type="so")
mod3_SCDU<-occMod(model=list(psi~Long,p~1),data=SCDU,type="so")
mod4_SCDU<-occMod(model=list(psi~Lat+Long,p~1),data=SCDU,type="so")
mod5_SCDU<-occMod(model=list(psi~Hab,p~1),data=SCDU,type="so")
mod6_SCDU<-occMod(model=list(psi~Hab+Depth,p~1),data=SCDU,type="so")
mod7_SCDU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SCDU,type="so")
mod8_SCDU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SCDU,type="so")
mod9_SCDU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SCDU,type="so")
mod10_SCDU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCDU,type="so")
mod11_SCDU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCDU,type="so")
mod12_SCDU<-occMod(model=list(psi~1,p~Effort),data=SCDU,type="so")
mod13_SCDU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCDU,type="so")
mod14_SCDU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SCDU,type="so")
mod15_SCDU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SCDU,type="so")
mod16_SCDU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCDU,type="so")
mod17_SCDU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SCDU,type="so")
mod18_SCDU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCDU,type="so")
mod19_SCDU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCDU,type="so")
mod20_SCDU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SCDU,type="so")

SCDU_models<-list(mod1_SCDU,mod2_SCDU,mod3_SCDU,mod4_SCDU,mod5_SCDU,mod6_SCDU,mod7_SCDU,mod8_SCDU,mod9_SCDU,mod10_SCDU,mod11_SCDU,mod12_SCDU,mod13_SCDU,mod14_SCDU,mod15_SCDU,mod16_SCDU,mod17_SCDU,mod18_SCDU,mod19_SCDU,mod20_SCDU)
SCDU_results<-createAicTable(SCDU_models)
summary(SCDU_results)
capture.output(SCDU_results,file="nwhi_SCDU.txt")

write.table((SCDU_results[["table"]]),file = "nwhi_SCDU_AICTable.csv",sep = ",")

SCDU.psi.ma<-modAvg(aic.tab=SCDU_results,param="psi",index = 1:nrow(SCDU_results$table),conf = 0.95,predict = F,global_nwhi)
SCDU.p.ma<-modAvg(aic.tab=SCDU_results,param="p",index = 1:nrow(SCDU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SCDU.psi.ma,file="nwhi_SCDU_psi.csv",sep=",")
write.table(SCDU.p.ma,file="nwhi_SCDU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SCLY")
getwd()

SCLY_count<-read.csv("SCLY_count.csv")

SCLY_count<-data.frame(SCLY_count,row.names = 1)

SCLY<-createPao(data=SCLY_count,unitcov=hab,survcov=obs)

is.pao(SCLY)

names(SCLY)
class(SCLY)

SCLY$unitcov
SCLY$survcov

mod1_SCLY<-occMod(model=list(psi~1,p~1),data=SCLY,type="so")
mod2_SCLY<-occMod(model=list(psi~Lat,p~1),data=SCLY,type="so")
mod3_SCLY<-occMod(model=list(psi~Long,p~1),data=SCLY,type="so")
mod4_SCLY<-occMod(model=list(psi~Lat+Long,p~1),data=SCLY,type="so")
mod5_SCLY<-occMod(model=list(psi~Hab,p~1),data=SCLY,type="so")
mod6_SCLY<-occMod(model=list(psi~Hab+Depth,p~1),data=SCLY,type="so")
mod7_SCLY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SCLY,type="so")
mod8_SCLY<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SCLY,type="so")
mod9_SCLY<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SCLY,type="so")
mod10_SCLY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCLY,type="so")
mod11_SCLY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCLY,type="so")
mod12_SCLY<-occMod(model=list(psi~1,p~Effort),data=SCLY,type="so")
mod13_SCLY<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCLY,type="so")
mod14_SCLY<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SCLY,type="so")
mod15_SCLY<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SCLY,type="so")
mod16_SCLY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCLY,type="so")
mod17_SCLY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SCLY,type="so")
mod18_SCLY<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCLY,type="so")
mod19_SCLY<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCLY,type="so")
mod20_SCLY<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SCLY,type="so")

SCLY_models<-list(mod1_SCLY,mod2_SCLY,mod3_SCLY,mod4_SCLY,mod5_SCLY,mod6_SCLY,mod7_SCLY,mod8_SCLY,mod9_SCLY,mod10_SCLY,mod11_SCLY,mod12_SCLY,mod13_SCLY,mod14_SCLY,mod15_SCLY,mod16_SCLY,mod17_SCLY,mod18_SCLY,mod19_SCLY,mod20_SCLY)
SCLY_results<-createAicTable(SCLY_models)
summary(SCLY_results)
capture.output(SCLY_results,file="nwhi_SCLY.txt")

write.table((SCLY_results[["table"]]),file = "nwhi_SCLY_AICTable.csv",sep = ",")

SCLY.psi.ma<-modAvg(aic.tab=SCLY_results,param="psi",index = 1:nrow(SCLY_results$table),conf = 0.95,predict = F,global_nwhi)
SCLY.p.ma<-modAvg(aic.tab=SCLY_results,param="p",index = 1:nrow(SCLY_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SCLY.psi.ma,file="nwhi_SCLY_psi.csv",sep=",")
write.table(SCLY.p.ma,file="nwhi_SCLY_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SCPS")
getwd()

SCPS_count<-read.csv("SCPS_count.csv")

SCPS_count<-data.frame(SCPS_count,row.names = 1)

SCPS<-createPao(data=SCPS_count,unitcov=hab,survcov=obs)

is.pao(SCPS)

names(SCPS)
class(SCPS)

SCPS$unitcov
SCPS$survcov

mod1_SCPS<-occMod(model=list(psi~1,p~1),data=SCPS,type="so")
mod2_SCPS<-occMod(model=list(psi~Lat,p~1),data=SCPS,type="so")
mod3_SCPS<-occMod(model=list(psi~Long,p~1),data=SCPS,type="so")
mod4_SCPS<-occMod(model=list(psi~Lat+Long,p~1),data=SCPS,type="so")
mod5_SCPS<-occMod(model=list(psi~Hab,p~1),data=SCPS,type="so")
mod6_SCPS<-occMod(model=list(psi~Hab+Depth,p~1),data=SCPS,type="so")
mod7_SCPS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SCPS,type="so")
mod8_SCPS<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SCPS,type="so")
mod9_SCPS<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SCPS,type="so")
mod10_SCPS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCPS,type="so")
mod11_SCPS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCPS,type="so")
mod12_SCPS<-occMod(model=list(psi~1,p~Effort),data=SCPS,type="so")
mod13_SCPS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCPS,type="so")
mod14_SCPS<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SCPS,type="so")
mod15_SCPS<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SCPS,type="so")
mod16_SCPS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCPS,type="so")
mod17_SCPS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SCPS,type="so")
mod18_SCPS<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCPS,type="so")
mod19_SCPS<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCPS,type="so")
mod20_SCPS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SCPS,type="so")

SCPS_models<-list(mod1_SCPS,mod2_SCPS,mod3_SCPS,mod4_SCPS,mod5_SCPS,mod6_SCPS,mod7_SCPS,mod8_SCPS,mod9_SCPS,mod10_SCPS,mod11_SCPS,mod12_SCPS,mod13_SCPS,mod14_SCPS,mod15_SCPS,mod16_SCPS,mod17_SCPS,mod18_SCPS,mod19_SCPS,mod20_SCPS)
SCPS_results<-createAicTable(SCPS_models)
summary(SCPS_results)
capture.output(SCPS_results,file="nwhi_SCPS.txt")

write.table((SCPS_results[["table"]]),file = "nwhi_SCPS_AICTable.csv",sep = ",")

SCPS.psi.ma<-modAvg(aic.tab=SCPS_results,param="psi",index = 1:nrow(SCPS_results$table),conf = 0.95,predict = F,global_nwhi)
SCPS.p.ma<-modAvg(aic.tab=SCPS_results,param="p",index = 1:nrow(SCPS_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SCPS.psi.ma,file="nwhi_SCPS_psi.csv",sep=",")
write.table(SCPS.p.ma,file="nwhi_SCPS_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SCRU")
getwd()

SCRU_count<-read.csv("SCRU_count.csv")

SCRU_count<-data.frame(SCRU_count,row.names = 1)

SCRU<-createPao(data=SCRU_count,unitcov=hab,survcov=obs)

is.pao(SCRU)

names(SCRU)
class(SCRU)

SCRU$unitcov
SCRU$survcov

mod1_SCRU<-occMod(model=list(psi~1,p~1),data=SCRU,type="so")
mod2_SCRU<-occMod(model=list(psi~Lat,p~1),data=SCRU,type="so")
mod3_SCRU<-occMod(model=list(psi~Long,p~1),data=SCRU,type="so")
mod4_SCRU<-occMod(model=list(psi~Lat+Long,p~1),data=SCRU,type="so")
mod5_SCRU<-occMod(model=list(psi~Hab,p~1),data=SCRU,type="so")
mod6_SCRU<-occMod(model=list(psi~Hab+Depth,p~1),data=SCRU,type="so")
mod7_SCRU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SCRU,type="so")
mod8_SCRU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SCRU,type="so")
mod9_SCRU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SCRU,type="so")
mod10_SCRU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCRU,type="so")
mod11_SCRU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCRU,type="so")
mod12_SCRU<-occMod(model=list(psi~1,p~Effort),data=SCRU,type="so")
mod13_SCRU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCRU,type="so")
mod14_SCRU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SCRU,type="so")
mod15_SCRU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SCRU,type="so")
mod16_SCRU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCRU,type="so")
mod17_SCRU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SCRU,type="so")
mod18_SCRU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCRU,type="so")
mod19_SCRU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCRU,type="so")
mod20_SCRU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SCRU,type="so")

SCRU_models<-list(mod1_SCRU,mod2_SCRU,mod3_SCRU,mod4_SCRU,mod5_SCRU,mod6_SCRU,mod7_SCRU,mod8_SCRU,mod9_SCRU,mod10_SCRU,mod11_SCRU,mod12_SCRU,mod13_SCRU,mod14_SCRU,mod15_SCRU,mod16_SCRU,mod17_SCRU,mod18_SCRU,mod19_SCRU,mod20_SCRU)
SCRU_results<-createAicTable(SCRU_models)
summary(SCRU_results)
capture.output(SCRU_results,file="nwhi_SCRU.txt")

write.table((SCRU_results[["table"]]),file = "nwhi_SCRU_AICTable.csv",sep = ",")

SCRU.psi.ma<-modAvg(aic.tab=SCRU_results,param="psi",index = 1:nrow(SCRU_results$table),conf = 0.95,predict = F,global_nwhi)
SCRU.p.ma<-modAvg(aic.tab=SCRU_results,param="p",index = 1:nrow(SCRU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SCRU.psi.ma,file="nwhi_SCRU_psi.csv",sep=",")
write.table(SCRU.p.ma,file="nwhi_SCRU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SCSP")
getwd()

SCSP_count<-read.csv("SCSP_count.csv")

SCSP_count<-data.frame(SCSP_count,row.names = 1)

SCSP<-createPao(data=SCSP_count,unitcov=hab,survcov=obs)

is.pao(SCSP)

names(SCSP)
class(SCSP)

SCSP$unitcov
SCSP$survcov

mod1_SCSP<-occMod(model=list(psi~1,p~1),data=SCSP,type="so")
mod2_SCSP<-occMod(model=list(psi~Lat,p~1),data=SCSP,type="so")
mod3_SCSP<-occMod(model=list(psi~Long,p~1),data=SCSP,type="so")
mod4_SCSP<-occMod(model=list(psi~Lat+Long,p~1),data=SCSP,type="so")
mod5_SCSP<-occMod(model=list(psi~Hab,p~1),data=SCSP,type="so")
mod6_SCSP<-occMod(model=list(psi~Hab+Depth,p~1),data=SCSP,type="so")
mod7_SCSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SCSP,type="so")
mod8_SCSP<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SCSP,type="so")
mod9_SCSP<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SCSP,type="so")
mod10_SCSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCSP,type="so")
mod11_SCSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCSP,type="so")
mod12_SCSP<-occMod(model=list(psi~1,p~Effort),data=SCSP,type="so")
mod13_SCSP<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCSP,type="so")
mod14_SCSP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SCSP,type="so")
mod15_SCSP<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SCSP,type="so")
mod16_SCSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SCSP,type="so")
mod17_SCSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SCSP,type="so")
mod18_SCSP<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SCSP,type="so")
mod19_SCSP<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SCSP,type="so")
mod20_SCSP<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SCSP,type="so")

SCSP_models<-list(mod1_SCSP,mod2_SCSP,mod3_SCSP,mod4_SCSP,mod5_SCSP,mod6_SCSP,mod7_SCSP,mod8_SCSP,mod9_SCSP,mod10_SCSP,mod11_SCSP,mod12_SCSP,mod13_SCSP,mod14_SCSP,mod15_SCSP,mod16_SCSP,mod17_SCSP,mod18_SCSP,mod19_SCSP,mod20_SCSP)
SCSP_results<-createAicTable(SCSP_models)
summary(SCSP_results)
capture.output(SCSP_results,file="nwhi_SCSP.txt")

write.table((SCSP_results[["table"]]),file = "nwhi_SCSP_AICTable.csv",sep = ",")

SCSP.psi.ma<-modAvg(aic.tab=SCSP_results,param="psi",index = 1:nrow(SCSP_results$table),conf = 0.95,predict = F,global_nwhi)
SCSP.p.ma<-modAvg(aic.tab=SCSP_results,param="p",index = 1:nrow(SCSP_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SCSP.psi.ma,file="nwhi_SCSP_psi.csv",sep=",")
write.table(SCSP.p.ma,file="nwhi_SCSP_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SEBA")
getwd()

SEBA_count<-read.csv("SEBA_count.csv")

SEBA_count<-data.frame(SEBA_count,row.names = 1)

SEBA<-createPao(data=SEBA_count,unitcov=hab,survcov=obs)

is.pao(SEBA)

names(SEBA)
class(SEBA)

SEBA$unitcov
SEBA$survcov

mod1_SEBA<-occMod(model=list(psi~1,p~1),data=SEBA,type="so")
mod2_SEBA<-occMod(model=list(psi~Lat,p~1),data=SEBA,type="so")
mod3_SEBA<-occMod(model=list(psi~Long,p~1),data=SEBA,type="so")
mod4_SEBA<-occMod(model=list(psi~Lat+Long,p~1),data=SEBA,type="so")
mod5_SEBA<-occMod(model=list(psi~Hab,p~1),data=SEBA,type="so")
mod6_SEBA<-occMod(model=list(psi~Hab+Depth,p~1),data=SEBA,type="so")
mod7_SEBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SEBA,type="so")
mod8_SEBA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SEBA,type="so")
mod9_SEBA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SEBA,type="so")
mod10_SEBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SEBA,type="so")
mod11_SEBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SEBA,type="so")
mod12_SEBA<-occMod(model=list(psi~1,p~Effort),data=SEBA,type="so")
mod13_SEBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SEBA,type="so")
mod14_SEBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SEBA,type="so")
mod15_SEBA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SEBA,type="so")
mod16_SEBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SEBA,type="so")
mod17_SEBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SEBA,type="so")
mod18_SEBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SEBA,type="so")
mod19_SEBA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SEBA,type="so")
mod20_SEBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SEBA,type="so")

SEBA_models<-list(mod1_SEBA,mod2_SEBA,mod3_SEBA,mod4_SEBA,mod5_SEBA,mod6_SEBA,mod7_SEBA,mod8_SEBA,mod9_SEBA,mod10_SEBA,mod11_SEBA,mod12_SEBA,mod13_SEBA,mod14_SEBA,mod15_SEBA,mod16_SEBA,mod17_SEBA,mod18_SEBA,mod19_SEBA,mod20_SEBA)
SEBA_results<-createAicTable(SEBA_models)
summary(SEBA_results)
capture.output(SEBA_results,file="nwhi_SEBA.txt")

write.table((SEBA_results[["table"]]),file = "nwhi_SEBA_AICTable.csv",sep = ",")

SEBA.psi.ma<-modAvg(aic.tab=SEBA_results,param="psi",index = 1:nrow(SEBA_results$table),conf = 0.95,predict = F,global_nwhi)
SEBA.p.ma<-modAvg(aic.tab=SEBA_results,param="p",index = 1:nrow(SEBA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SEBA.psi.ma,file="nwhi_SEBA_psi.csv",sep=",")
write.table(SEBA.p.ma,file="nwhi_SEBA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SECO")
getwd()

SECO_count<-read.csv("SECO_count.csv")

SECO_count<-data.frame(SECO_count,row.names = 1)

SECO<-createPao(data=SECO_count,unitcov=hab,survcov=obs)

is.pao(SECO)

names(SECO)
class(SECO)

SECO$unitcov
SECO$survcov

mod1_SECO<-occMod(model=list(psi~1,p~1),data=SECO,type="so")
mod2_SECO<-occMod(model=list(psi~Lat,p~1),data=SECO,type="so")
mod3_SECO<-occMod(model=list(psi~Long,p~1),data=SECO,type="so")
mod4_SECO<-occMod(model=list(psi~Lat+Long,p~1),data=SECO,type="so")
mod5_SECO<-occMod(model=list(psi~Hab,p~1),data=SECO,type="so")
mod6_SECO<-occMod(model=list(psi~Hab+Depth,p~1),data=SECO,type="so")
mod7_SECO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SECO,type="so")
mod8_SECO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SECO,type="so")
mod9_SECO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SECO,type="so")
mod10_SECO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SECO,type="so")
mod11_SECO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SECO,type="so")
mod12_SECO<-occMod(model=list(psi~1,p~Effort),data=SECO,type="so")
mod13_SECO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SECO,type="so")
mod14_SECO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SECO,type="so")
mod15_SECO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SECO,type="so")
mod16_SECO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SECO,type="so")
mod17_SECO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SECO,type="so")
mod18_SECO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SECO,type="so")
mod19_SECO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SECO,type="so")
mod20_SECO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SECO,type="so")

SECO_models<-list(mod1_SECO,mod2_SECO,mod3_SECO,mod4_SECO,mod5_SECO,mod6_SECO,mod7_SECO,mod8_SECO,mod9_SECO,mod10_SECO,mod11_SECO,mod12_SECO,mod13_SECO,mod14_SECO,mod15_SECO,mod16_SECO,mod17_SECO,mod18_SECO,mod19_SECO,mod20_SECO)
SECO_results<-createAicTable(SECO_models)
summary(SECO_results)
capture.output(SECO_results,file="nwhi_SECO.txt")

write.table((SECO_results[["table"]]),file = "nwhi_SECO_AICTable.csv",sep = ",")

SECO.psi.ma<-modAvg(aic.tab=SECO_results,param="psi",index = 1:nrow(SECO_results$table),conf = 0.95,predict = F,global_nwhi)
SECO.p.ma<-modAvg(aic.tab=SECO_results,param="p",index = 1:nrow(SECO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SECO.psi.ma,file="nwhi_SECO_psi.csv",sep=",")
write.table(SECO.p.ma,file="nwhi_SECO_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SEDU")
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
capture.output(sedu_results,file="nwhi_sedu.txt")

write.table((sedu_results[["table"]]),file = "nwhi_sedu_AICTable.csv",sep = ",")

sedu.psi.ma<-modAvg(aic.tab=sedu_results,param="psi",index = 1:nrow(sedu_results$table),conf = 0.95,predict = F,global_nwhi)
sedu.p.ma<-modAvg(aic.tab=sedu_results,param="p",index = 1:nrow(sedu_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(sedu.psi.ma,file="nwhi_sedu_psi.csv",sep=",")
write.table(sedu.p.ma,file="nwhi_sedu_p.csv",sep=",")
#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SPBA")
getwd()

SPBA_count<-read.csv("SPBA_count.csv")

SPBA_count<-data.frame(SPBA_count,row.names = 1)

SPBA<-createPao(data=SPBA_count,unitcov=hab,survcov=obs)

is.pao(SPBA)

names(SPBA)
class(SPBA)

SPBA$unitcov
SPBA$survcov

mod1_SPBA<-occMod(model=list(psi~1,p~1),data=SPBA,type="so")
mod2_SPBA<-occMod(model=list(psi~Lat,p~1),data=SPBA,type="so")
mod3_SPBA<-occMod(model=list(psi~Long,p~1),data=SPBA,type="so")
mod4_SPBA<-occMod(model=list(psi~Lat+Long,p~1),data=SPBA,type="so")
mod5_SPBA<-occMod(model=list(psi~Hab,p~1),data=SPBA,type="so")
mod6_SPBA<-occMod(model=list(psi~Hab+Depth,p~1),data=SPBA,type="so")
mod7_SPBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SPBA,type="so")
mod8_SPBA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SPBA,type="so")
mod9_SPBA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SPBA,type="so")
mod10_SPBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SPBA,type="so")
mod11_SPBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SPBA,type="so")
mod12_SPBA<-occMod(model=list(psi~1,p~Effort),data=SPBA,type="so")
mod13_SPBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SPBA,type="so")
mod14_SPBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SPBA,type="so")
mod15_SPBA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SPBA,type="so")
mod16_SPBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SPBA,type="so")
mod17_SPBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SPBA,type="so")
mod18_SPBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SPBA,type="so")
mod19_SPBA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SPBA,type="so")
mod20_SPBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SPBA,type="so")

SPBA_models<-list(mod1_SPBA,mod2_SPBA,mod3_SPBA,mod4_SPBA,mod5_SPBA,mod6_SPBA,mod7_SPBA,mod8_SPBA,mod9_SPBA,mod10_SPBA,mod11_SPBA,mod12_SPBA,mod13_SPBA,mod14_SPBA,mod15_SPBA,mod16_SPBA,mod17_SPBA,mod18_SPBA,mod19_SPBA,mod20_SPBA)
SPBA_results<-createAicTable(SPBA_models)
summary(SPBA_results)
capture.output(SPBA_results,file="nwhi_SPBA.txt")

write.table((SPBA_results[["table"]]),file = "nwhi_SPBA_AICTable.csv",sep = ",")

SPBA.psi.ma<-modAvg(aic.tab=SPBA_results,param="psi",index = 1:nrow(SPBA_results$table),conf = 0.95,predict = F,global_nwhi)
SPBA.p.ma<-modAvg(aic.tab=SPBA_results,param="p",index = 1:nrow(SPBA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SPBA.psi.ma,file="nwhi_SPBA_psi.csv",sep=",")
write.table(SPBA.p.ma,file="nwhi_SPBA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SPDE")
getwd()

SPDE_count<-read.csv("SPDE_count.csv")

SPDE_count<-data.frame(SPDE_count,row.names = 1)

SPDE<-createPao(data=SPDE_count,unitcov=hab,survcov=obs)

is.pao(SPDE)

names(SPDE)
class(SPDE)

SPDE$unitcov
SPDE$survcov

mod1_SPDE<-occMod(model=list(psi~1,p~1),data=SPDE,type="so")
mod2_SPDE<-occMod(model=list(psi~Lat,p~1),data=SPDE,type="so")
mod3_SPDE<-occMod(model=list(psi~Long,p~1),data=SPDE,type="so")
mod4_SPDE<-occMod(model=list(psi~Lat+Long,p~1),data=SPDE,type="so")
mod5_SPDE<-occMod(model=list(psi~Hab,p~1),data=SPDE,type="so")
mod6_SPDE<-occMod(model=list(psi~Hab+Depth,p~1),data=SPDE,type="so")
mod7_SPDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SPDE,type="so")
mod8_SPDE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SPDE,type="so")
mod9_SPDE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SPDE,type="so")
mod10_SPDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SPDE,type="so")
mod11_SPDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SPDE,type="so")
mod12_SPDE<-occMod(model=list(psi~1,p~Effort),data=SPDE,type="so")
mod13_SPDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SPDE,type="so")
mod14_SPDE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SPDE,type="so")
mod15_SPDE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SPDE,type="so")
mod16_SPDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SPDE,type="so")
mod17_SPDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SPDE,type="so")
mod18_SPDE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SPDE,type="so")
mod19_SPDE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SPDE,type="so")
mod20_SPDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SPDE,type="so")

SPDE_models<-list(mod1_SPDE,mod2_SPDE,mod3_SPDE,mod4_SPDE,mod5_SPDE,mod6_SPDE,mod7_SPDE,mod8_SPDE,mod9_SPDE,mod10_SPDE,mod11_SPDE,mod12_SPDE,mod13_SPDE,mod14_SPDE,mod15_SPDE,mod16_SPDE,mod17_SPDE,mod18_SPDE,mod19_SPDE,mod20_SPDE)
SPDE_results<-createAicTable(SPDE_models)
summary(SPDE_results)
capture.output(SPDE_results,file="nwhi_SPDE.txt")

write.table((SPDE_results[["table"]]),file = "nwhi_SPDE_AICTable.csv",sep = ",")

SPDE.psi.ma<-modAvg(aic.tab=SPDE_results,param="psi",index = 1:nrow(SPDE_results$table),conf = 0.95,predict = F,global_nwhi)
SPDE.p.ma<-modAvg(aic.tab=SPDE_results,param="p",index = 1:nrow(SPDE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SPDE.psi.ma,file="nwhi_SPDE_psi.csv",sep=",")
write.table(SPDE.p.ma,file="nwhi_SPDE_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/STBA")
getwd()

STBA_count<-read.csv("STBA_count.csv")

STBA_count<-data.frame(STBA_count,row.names = 1)

STBA<-createPao(data=STBA_count,unitcov=hab,survcov=obs)

is.pao(STBA)

names(STBA)
class(STBA)

STBA$unitcov
STBA$survcov

mod1_STBA<-occMod(model=list(psi~1,p~1),data=STBA,type="so")
mod2_STBA<-occMod(model=list(psi~Lat,p~1),data=STBA,type="so")
mod3_STBA<-occMod(model=list(psi~Long,p~1),data=STBA,type="so")
mod4_STBA<-occMod(model=list(psi~Lat+Long,p~1),data=STBA,type="so")
mod5_STBA<-occMod(model=list(psi~Hab,p~1),data=STBA,type="so")
mod6_STBA<-occMod(model=list(psi~Hab+Depth,p~1),data=STBA,type="so")
mod7_STBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=STBA,type="so")
mod8_STBA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=STBA,type="so")
mod9_STBA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=STBA,type="so")
mod10_STBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=STBA,type="so")
mod11_STBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=STBA,type="so")
mod12_STBA<-occMod(model=list(psi~1,p~Effort),data=STBA,type="so")
mod13_STBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=STBA,type="so")
mod14_STBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=STBA,type="so")
mod15_STBA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=STBA,type="so")
mod16_STBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=STBA,type="so")
mod17_STBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=STBA,type="so")
mod18_STBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=STBA,type="so")
mod19_STBA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=STBA,type="so")
mod20_STBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=STBA,type="so")

STBA_models<-list(mod1_STBA,mod2_STBA,mod3_STBA,mod4_STBA,mod5_STBA,mod6_STBA,mod7_STBA,mod8_STBA,mod9_STBA,mod10_STBA,mod11_STBA,mod12_STBA,mod13_STBA,mod14_STBA,mod15_STBA,mod16_STBA,mod17_STBA,mod18_STBA,mod19_STBA,mod20_STBA)
STBA_results<-createAicTable(STBA_models)
summary(STBA_results)
capture.output(STBA_results,file="nwhi_STBA.txt")

write.table((STBA_results[["table"]]),file = "nwhi_STBA_AICTable.csv",sep = ",")

STBA.psi.ma<-modAvg(aic.tab=STBA_results,param="psi",index = 1:nrow(STBA_results$table),conf = 0.95,predict = F,global_nwhi)
STBA.p.ma<-modAvg(aic.tab=STBA_results,param="p",index = 1:nrow(STBA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(STBA.psi.ma,file="nwhi_STBA_psi.csv",sep=",")
write.table(STBA.p.ma,file="nwhi_STBA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/STFA")
getwd()

STFA_count<-read.csv("STFA_count.csv")

STFA_count<-data.frame(STFA_count,row.names = 1)

STFA<-createPao(data=STFA_count,unitcov=hab,survcov=obs)

is.pao(STFA)

names(STFA)
class(STFA)

STFA$unitcov
STFA$survcov

mod1_STFA<-occMod(model=list(psi~1,p~1),data=STFA,type="so")
mod2_STFA<-occMod(model=list(psi~Lat,p~1),data=STFA,type="so")
mod3_STFA<-occMod(model=list(psi~Long,p~1),data=STFA,type="so")
mod4_STFA<-occMod(model=list(psi~Lat+Long,p~1),data=STFA,type="so")
mod5_STFA<-occMod(model=list(psi~Hab,p~1),data=STFA,type="so")
mod6_STFA<-occMod(model=list(psi~Hab+Depth,p~1),data=STFA,type="so")
mod7_STFA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=STFA,type="so")
mod8_STFA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=STFA,type="so")
mod9_STFA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=STFA,type="so")
mod10_STFA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=STFA,type="so")
mod11_STFA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=STFA,type="so")
mod12_STFA<-occMod(model=list(psi~1,p~Effort),data=STFA,type="so")
mod13_STFA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=STFA,type="so")
mod14_STFA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=STFA,type="so")
mod15_STFA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=STFA,type="so")
mod16_STFA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=STFA,type="so")
mod17_STFA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=STFA,type="so")
mod18_STFA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=STFA,type="so")
mod19_STFA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=STFA,type="so")
mod20_STFA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=STFA,type="so")

STFA_models<-list(mod1_STFA,mod2_STFA,mod3_STFA,mod4_STFA,mod5_STFA,mod6_STFA,mod7_STFA,mod8_STFA,mod9_STFA,mod10_STFA,mod11_STFA,mod12_STFA,mod13_STFA,mod14_STFA,mod15_STFA,mod16_STFA,mod17_STFA,mod18_STFA,mod19_STFA,mod20_STFA)
STFA_results<-createAicTable(STFA_models)
summary(STFA_results)
capture.output(STFA_results,file="nwhi_STFA.txt")

write.table((STFA_results[["table"]]),file = "nwhi_STFA_AICTable.csv",sep = ",")

STFA.psi.ma<-modAvg(aic.tab=STFA_results,param="psi",index = 1:nrow(STFA_results$table),conf = 0.95,predict = F,global_nwhi)
STFA.p.ma<-modAvg(aic.tab=STFA_results,param="p",index = 1:nrow(STFA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(STFA.psi.ma,file="nwhi_STFA_psi.csv",sep=",")
write.table(STFA.p.ma,file="nwhi_STFA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SUBU")
getwd()

SUBU_count<-read.csv("SUBU_count.csv")

SUBU_count<-data.frame(SUBU_count,row.names = 1)

SUBU<-createPao(data=SUBU_count,unitcov=hab,survcov=obs)

is.pao(SUBU)

names(SUBU)
class(SUBU)

SUBU$unitcov
SUBU$survcov

mod1_SUBU<-occMod(model=list(psi~1,p~1),data=SUBU,type="so")
mod2_SUBU<-occMod(model=list(psi~Lat,p~1),data=SUBU,type="so")
mod3_SUBU<-occMod(model=list(psi~Long,p~1),data=SUBU,type="so")
mod4_SUBU<-occMod(model=list(psi~Lat+Long,p~1),data=SUBU,type="so")
mod5_SUBU<-occMod(model=list(psi~Hab,p~1),data=SUBU,type="so")
mod6_SUBU<-occMod(model=list(psi~Hab+Depth,p~1),data=SUBU,type="so")
mod7_SUBU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SUBU,type="so")
mod8_SUBU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SUBU,type="so")
mod9_SUBU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SUBU,type="so")
mod10_SUBU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SUBU,type="so")
mod11_SUBU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SUBU,type="so")
mod12_SUBU<-occMod(model=list(psi~1,p~Effort),data=SUBU,type="so")
mod13_SUBU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SUBU,type="so")
mod14_SUBU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SUBU,type="so")
mod15_SUBU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SUBU,type="so")
mod16_SUBU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SUBU,type="so")
mod17_SUBU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SUBU,type="so")
mod18_SUBU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SUBU,type="so")
mod19_SUBU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SUBU,type="so")
mod20_SUBU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SUBU,type="so")

SUBU_models<-list(mod1_SUBU,mod2_SUBU,mod3_SUBU,mod4_SUBU,mod5_SUBU,mod6_SUBU,mod7_SUBU,mod8_SUBU,mod9_SUBU,mod10_SUBU,mod11_SUBU,mod12_SUBU,mod13_SUBU,mod14_SUBU,mod15_SUBU,mod16_SUBU,mod17_SUBU,mod18_SUBU,mod19_SUBU,mod20_SUBU)
SUBU_results<-createAicTable(SUBU_models)
summary(SUBU_results)
capture.output(SUBU_results,file="nwhi_SUBU.txt")

write.table((SUBU_results[["table"]]),file = "nwhi_SUBU_AICTable.csv",sep = ",")

SUBU.psi.ma<-modAvg(aic.tab=SUBU_results,param="psi",index = 1:nrow(SUBU_results$table),conf = 0.95,predict = F,global_nwhi)
SUBU.p.ma<-modAvg(aic.tab=SUBU_results,param="p",index = 1:nrow(SUBU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SUBU.psi.ma,file="nwhi_SUBU_psi.csv",sep=",")
write.table(SUBU.p.ma,file="nwhi_SUBU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SUFR")
getwd()

SUFR_count<-read.csv("SUFR_count.csv")

SUFR_count<-data.frame(SUFR_count,row.names = 1)

SUFR<-createPao(data=SUFR_count,unitcov=hab,survcov=obs)

is.pao(SUFR)

names(SUFR)
class(SUFR)

SUFR$unitcov
SUFR$survcov

mod1_SUFR<-occMod(model=list(psi~1,p~1),data=SUFR,type="so")
mod2_SUFR<-occMod(model=list(psi~Lat,p~1),data=SUFR,type="so")
mod3_SUFR<-occMod(model=list(psi~Long,p~1),data=SUFR,type="so")
mod4_SUFR<-occMod(model=list(psi~Lat+Long,p~1),data=SUFR,type="so")
mod5_SUFR<-occMod(model=list(psi~Hab,p~1),data=SUFR,type="so")
mod6_SUFR<-occMod(model=list(psi~Hab+Depth,p~1),data=SUFR,type="so")
mod7_SUFR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SUFR,type="so")
mod8_SUFR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SUFR,type="so")
mod9_SUFR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SUFR,type="so")
mod10_SUFR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SUFR,type="so")
mod11_SUFR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SUFR,type="so")
mod12_SUFR<-occMod(model=list(psi~1,p~Effort),data=SUFR,type="so")
mod13_SUFR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SUFR,type="so")
mod14_SUFR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SUFR,type="so")
mod15_SUFR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SUFR,type="so")
mod16_SUFR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SUFR,type="so")
mod17_SUFR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SUFR,type="so")
mod18_SUFR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SUFR,type="so")
mod19_SUFR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SUFR,type="so")
mod20_SUFR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SUFR,type="so")

SUFR_models<-list(mod1_SUFR,mod2_SUFR,mod3_SUFR,mod4_SUFR,mod5_SUFR,mod6_SUFR,mod7_SUFR,mod8_SUFR,mod9_SUFR,mod10_SUFR,mod11_SUFR,mod12_SUFR,mod13_SUFR,mod14_SUFR,mod15_SUFR,mod16_SUFR,mod17_SUFR,mod18_SUFR,mod19_SUFR,mod20_SUFR)
SUFR_results<-createAicTable(SUFR_models)
summary(SUFR_results)
capture.output(SUFR_results,file="nwhi_SUFR.txt")

write.table((SUFR_results[["table"]]),file = "nwhi_SUFR_AICTable.csv",sep = ",")

SUFR.psi.ma<-modAvg(aic.tab=SUFR_results,param="psi",index = 1:nrow(SUFR_results$table),conf = 0.95,predict = F,global_nwhi)
SUFR.p.ma<-modAvg(aic.tab=SUFR_results,param="p",index = 1:nrow(SUFR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SUFR.psi.ma,file="nwhi_SUFR_psi.csv",sep=",")
write.table(SUFR.p.ma,file="nwhi_SUFR_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SURG")
getwd()

SURG_count<-read.csv("SURG_count.csv")

SURG_count<-data.frame(SURG_count,row.names = 1)

SURG<-createPao(data=SURG_count,unitcov=hab,survcov=obs)

is.pao(SURG)

names(SURG)
class(SURG)

SURG$unitcov
SURG$survcov

mod1_SURG<-occMod(model=list(psi~1,p~1),data=SURG,type="so")
mod2_SURG<-occMod(model=list(psi~Lat,p~1),data=SURG,type="so")
mod3_SURG<-occMod(model=list(psi~Long,p~1),data=SURG,type="so")
mod4_SURG<-occMod(model=list(psi~Lat+Long,p~1),data=SURG,type="so")
mod5_SURG<-occMod(model=list(psi~Hab,p~1),data=SURG,type="so")
mod6_SURG<-occMod(model=list(psi~Hab+Depth,p~1),data=SURG,type="so")
mod7_SURG<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SURG,type="so")
mod8_SURG<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SURG,type="so")
mod9_SURG<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SURG,type="so")
mod10_SURG<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SURG,type="so")
mod11_SURG<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SURG,type="so")
mod12_SURG<-occMod(model=list(psi~1,p~Effort),data=SURG,type="so")
mod13_SURG<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SURG,type="so")
mod14_SURG<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SURG,type="so")
mod15_SURG<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SURG,type="so")
mod16_SURG<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SURG,type="so")
mod17_SURG<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SURG,type="so")
mod18_SURG<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SURG,type="so")
mod19_SURG<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SURG,type="so")
mod20_SURG<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SURG,type="so")

SURG_models<-list(mod1_SURG,mod2_SURG,mod3_SURG,mod4_SURG,mod5_SURG,mod6_SURG,mod7_SURG,mod8_SURG,mod9_SURG,mod10_SURG,mod11_SURG,mod12_SURG,mod13_SURG,mod14_SURG,mod15_SURG,mod16_SURG,mod17_SURG,mod18_SURG,mod19_SURG,mod20_SURG)
SURG_results<-createAicTable(SURG_models)
summary(SURG_results)
capture.output(SURG_results,file="nwhi_SURG.txt")

write.table((SURG_results[["table"]]),file = "nwhi_SURG_AICTable.csv",sep = ",")

SURG.psi.ma<-modAvg(aic.tab=SURG_results,param="psi",index = 1:nrow(SURG_results$table),conf = 0.95,predict = F,global_nwhi)
SURG.p.ma<-modAvg(aic.tab=SURG_results,param="p",index = 1:nrow(SURG_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SURG.psi.ma,file="nwhi_SURG_psi.csv",sep=",")
write.table(SURG.p.ma,file="nwhi_SURG_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SYBI")
getwd()

SYBI_count<-read.csv("SYBI_count.csv")

SYBI_count<-data.frame(SYBI_count,row.names = 1)

SYBI<-createPao(data=SYBI_count,unitcov=hab,survcov=obs)

is.pao(SYBI)

names(SYBI)
class(SYBI)

SYBI$unitcov
SYBI$survcov

mod1_SYBI<-occMod(model=list(psi~1,p~1),data=SYBI,type="so")
mod2_SYBI<-occMod(model=list(psi~Lat,p~1),data=SYBI,type="so")
mod3_SYBI<-occMod(model=list(psi~Long,p~1),data=SYBI,type="so")
mod4_SYBI<-occMod(model=list(psi~Lat+Long,p~1),data=SYBI,type="so")
mod5_SYBI<-occMod(model=list(psi~Hab,p~1),data=SYBI,type="so")
mod6_SYBI<-occMod(model=list(psi~Hab+Depth,p~1),data=SYBI,type="so")
mod7_SYBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SYBI,type="so")
mod8_SYBI<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SYBI,type="so")
mod9_SYBI<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SYBI,type="so")
mod10_SYBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SYBI,type="so")
mod11_SYBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SYBI,type="so")
mod12_SYBI<-occMod(model=list(psi~1,p~Effort),data=SYBI,type="so")
mod13_SYBI<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SYBI,type="so")
mod14_SYBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SYBI,type="so")
mod15_SYBI<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SYBI,type="so")
mod16_SYBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SYBI,type="so")
mod17_SYBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SYBI,type="so")
mod18_SYBI<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SYBI,type="so")
mod19_SYBI<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SYBI,type="so")
mod20_SYBI<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SYBI,type="so")

SYBI_models<-list(mod1_SYBI,mod2_SYBI,mod3_SYBI,mod4_SYBI,mod5_SYBI,mod6_SYBI,mod7_SYBI,mod8_SYBI,mod9_SYBI,mod10_SYBI,mod11_SYBI,mod12_SYBI,mod13_SYBI,mod14_SYBI,mod15_SYBI,mod16_SYBI,mod17_SYBI,mod18_SYBI,mod19_SYBI,mod20_SYBI)
SYBI_results<-createAicTable(SYBI_models)
summary(SYBI_results)
capture.output(SYBI_results,file="nwhi_SYBI.txt")

write.table((SYBI_results[["table"]]),file = "nwhi_SYBI_AICTable.csv",sep = ",")

SYBI.psi.ma<-modAvg(aic.tab=SYBI_results,param="psi",index = 1:nrow(SYBI_results$table),conf = 0.95,predict = F,global_nwhi)
SYBI.p.ma<-modAvg(aic.tab=SYBI_results,param="p",index = 1:nrow(SYBI_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SYBI.psi.ma,file="nwhi_SYBI_psi.csv",sep=",")
write.table(SYBI.p.ma,file="nwhi_SYBI_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SYDE")
getwd()

SYDE_count<-read.csv("SYDE_count.csv")

SYDE_count<-data.frame(SYDE_count,row.names = 1)

SYDE<-createPao(data=SYDE_count,unitcov=hab,survcov=obs)

is.pao(SYDE)

names(SYDE)
class(SYDE)

SYDE$unitcov
SYDE$survcov

mod1_SYDE<-occMod(model=list(psi~1,p~1),data=SYDE,type="so")
mod2_SYDE<-occMod(model=list(psi~Lat,p~1),data=SYDE,type="so")
mod3_SYDE<-occMod(model=list(psi~Long,p~1),data=SYDE,type="so")
mod4_SYDE<-occMod(model=list(psi~Lat+Long,p~1),data=SYDE,type="so")
mod5_SYDE<-occMod(model=list(psi~Hab,p~1),data=SYDE,type="so")
mod6_SYDE<-occMod(model=list(psi~Hab+Depth,p~1),data=SYDE,type="so")
mod7_SYDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SYDE,type="so")
mod8_SYDE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SYDE,type="so")
mod9_SYDE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SYDE,type="so")
mod10_SYDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SYDE,type="so")
mod11_SYDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SYDE,type="so")
mod12_SYDE<-occMod(model=list(psi~1,p~Effort),data=SYDE,type="so")
mod13_SYDE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SYDE,type="so")
mod14_SYDE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SYDE,type="so")
mod15_SYDE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SYDE,type="so")
mod16_SYDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SYDE,type="so")
mod17_SYDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SYDE,type="so")
mod18_SYDE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SYDE,type="so")
mod19_SYDE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SYDE,type="so")
mod20_SYDE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SYDE,type="so")

SYDE_models<-list(mod1_SYDE,mod2_SYDE,mod3_SYDE,mod4_SYDE,mod5_SYDE,mod6_SYDE,mod7_SYDE,mod8_SYDE,mod9_SYDE,mod10_SYDE,mod11_SYDE,mod12_SYDE,mod13_SYDE,mod14_SYDE,mod15_SYDE,mod16_SYDE,mod17_SYDE,mod18_SYDE,mod19_SYDE,mod20_SYDE)
SYDE_results<-createAicTable(SYDE_models)
summary(SYDE_results)
capture.output(SYDE_results,file="nwhi_SYDE.txt")

write.table((SYDE_results[["table"]]),file = "nwhi_SYDE_AICTable.csv",sep = ",")

SYDE.psi.ma<-modAvg(aic.tab=SYDE_results,param="psi",index = 1:nrow(SYDE_results$table),conf = 0.95,predict = F,global_nwhi)
SYDE.p.ma<-modAvg(aic.tab=SYDE_results,param="p",index = 1:nrow(SYDE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SYDE.psi.ma,file="nwhi_SYDE_psi.csv",sep=",")
write.table(SYDE.p.ma,file="nwhi_SYDE_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SYUL")
getwd()

SYUL_count<-read.csv("SYUL_count.csv")

SYUL_count<-data.frame(SYUL_count,row.names = 1)

SYUL<-createPao(data=SYUL_count,unitcov=hab,survcov=obs)

is.pao(SYUL)

names(SYUL)
class(SYUL)

SYUL$unitcov
SYUL$survcov

mod1_SYUL<-occMod(model=list(psi~1,p~1),data=SYUL,type="so")
mod2_SYUL<-occMod(model=list(psi~Lat,p~1),data=SYUL,type="so")
mod3_SYUL<-occMod(model=list(psi~Long,p~1),data=SYUL,type="so")
mod4_SYUL<-occMod(model=list(psi~Lat+Long,p~1),data=SYUL,type="so")
mod5_SYUL<-occMod(model=list(psi~Hab,p~1),data=SYUL,type="so")
mod6_SYUL<-occMod(model=list(psi~Hab+Depth,p~1),data=SYUL,type="so")
mod7_SYUL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SYUL,type="so")
mod8_SYUL<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SYUL,type="so")
mod9_SYUL<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SYUL,type="so")
mod10_SYUL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SYUL,type="so")
mod11_SYUL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SYUL,type="so")
mod12_SYUL<-occMod(model=list(psi~1,p~Effort),data=SYUL,type="so")
mod13_SYUL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SYUL,type="so")
mod14_SYUL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SYUL,type="so")
mod15_SYUL<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SYUL,type="so")
mod16_SYUL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SYUL,type="so")
mod17_SYUL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SYUL,type="so")
mod18_SYUL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SYUL,type="so")
mod19_SYUL<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SYUL,type="so")
mod20_SYUL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SYUL,type="so")

SYUL_models<-list(mod1_SYUL,mod2_SYUL,mod3_SYUL,mod4_SYUL,mod5_SYUL,mod6_SYUL,mod7_SYUL,mod8_SYUL,mod9_SYUL,mod10_SYUL,mod11_SYUL,mod12_SYUL,mod13_SYUL,mod14_SYUL,mod15_SYUL,mod16_SYUL,mod17_SYUL,mod18_SYUL,mod19_SYUL,mod20_SYUL)
SYUL_results<-createAicTable(SYUL_models)
summary(SYUL_results)
capture.output(SYUL_results,file="nwhi_SYUL.txt")

write.table((SYUL_results[["table"]]),file = "nwhi_SYUL_AICTable.csv",sep = ",")

SYUL.psi.ma<-modAvg(aic.tab=SYUL_results,param="psi",index = 1:nrow(SYUL_results$table),conf = 0.95,predict = F,global_nwhi)
SYUL.p.ma<-modAvg(aic.tab=SYUL_results,param="p",index = 1:nrow(SYUL_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SYUL.psi.ma,file="nwhi_SYUL_psi.csv",sep=",")
write.table(SYUL.p.ma,file="nwhi_SYUL_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/SYVA")
getwd()

SYVA_count<-read.csv("SYVA_count.csv")

SYVA_count<-data.frame(SYVA_count,row.names = 1)

SYVA<-createPao(data=SYVA_count,unitcov=hab,survcov=obs)

is.pao(SYVA)

names(SYVA)
class(SYVA)

SYVA$unitcov
SYVA$survcov

mod1_SYVA<-occMod(model=list(psi~1,p~1),data=SYVA,type="so")
mod2_SYVA<-occMod(model=list(psi~Lat,p~1),data=SYVA,type="so")
mod3_SYVA<-occMod(model=list(psi~Long,p~1),data=SYVA,type="so")
mod4_SYVA<-occMod(model=list(psi~Lat+Long,p~1),data=SYVA,type="so")
mod5_SYVA<-occMod(model=list(psi~Hab,p~1),data=SYVA,type="so")
mod6_SYVA<-occMod(model=list(psi~Hab+Depth,p~1),data=SYVA,type="so")
mod7_SYVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=SYVA,type="so")
mod8_SYVA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=SYVA,type="so")
mod9_SYVA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=SYVA,type="so")
mod10_SYVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SYVA,type="so")
mod11_SYVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SYVA,type="so")
mod12_SYVA<-occMod(model=list(psi~1,p~Effort),data=SYVA,type="so")
mod13_SYVA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SYVA,type="so")
mod14_SYVA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=SYVA,type="so")
mod15_SYVA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=SYVA,type="so")
mod16_SYVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=SYVA,type="so")
mod17_SYVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=SYVA,type="so")
mod18_SYVA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=SYVA,type="so")
mod19_SYVA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=SYVA,type="so")
mod20_SYVA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=SYVA,type="so")

SYVA_models<-list(mod1_SYVA,mod2_SYVA,mod3_SYVA,mod4_SYVA,mod5_SYVA,mod6_SYVA,mod7_SYVA,mod8_SYVA,mod9_SYVA,mod10_SYVA,mod11_SYVA,mod12_SYVA,mod13_SYVA,mod14_SYVA,mod15_SYVA,mod16_SYVA,mod17_SYVA,mod18_SYVA,mod19_SYVA,mod20_SYVA)
SYVA_results<-createAicTable(SYVA_models)
summary(SYVA_results)
capture.output(SYVA_results,file="nwhi_SYVA.txt")

write.table((SYVA_results[["table"]]),file = "nwhi_SYVA_AICTable.csv",sep = ",")

SYVA.psi.ma<-modAvg(aic.tab=SYVA_results,param="psi",index = 1:nrow(SYVA_results$table),conf = 0.95,predict = F,global_nwhi)
SYVA.p.ma<-modAvg(aic.tab=SYVA_results,param="p",index = 1:nrow(SYVA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(SYVA.psi.ma,file="nwhi_SYVA_psi.csv",sep=",")
write.table(SYVA.p.ma,file="nwhi_SYVA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/THBA")
getwd()

THBA_count<-read.csv("THBA_count.csv")

THBA_count<-data.frame(THBA_count,row.names = 1)

THBA<-createPao(data=THBA_count,unitcov=hab,survcov=obs)

is.pao(THBA)

names(THBA)
class(THBA)

THBA$unitcov
THBA$survcov

mod1_THBA<-occMod(model=list(psi~1,p~1),data=THBA,type="so")
mod2_THBA<-occMod(model=list(psi~Lat,p~1),data=THBA,type="so")
mod3_THBA<-occMod(model=list(psi~Long,p~1),data=THBA,type="so")
mod4_THBA<-occMod(model=list(psi~Lat+Long,p~1),data=THBA,type="so")
mod5_THBA<-occMod(model=list(psi~Hab,p~1),data=THBA,type="so")
mod6_THBA<-occMod(model=list(psi~Hab+Depth,p~1),data=THBA,type="so")
mod7_THBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=THBA,type="so")
mod8_THBA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=THBA,type="so")
mod9_THBA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=THBA,type="so")
mod10_THBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THBA,type="so")
mod11_THBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THBA,type="so")
mod12_THBA<-occMod(model=list(psi~1,p~Effort),data=THBA,type="so")
mod13_THBA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THBA,type="so")
mod14_THBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=THBA,type="so")
mod15_THBA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=THBA,type="so")
mod16_THBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THBA,type="so")
mod17_THBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=THBA,type="so")
mod18_THBA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THBA,type="so")
mod19_THBA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THBA,type="so")
mod20_THBA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=THBA,type="so")

THBA_models<-list(mod1_THBA,mod2_THBA,mod3_THBA,mod4_THBA,mod5_THBA,mod6_THBA,mod7_THBA,mod8_THBA,mod9_THBA,mod10_THBA,mod11_THBA,mod12_THBA,mod13_THBA,mod14_THBA,mod15_THBA,mod16_THBA,mod17_THBA,mod18_THBA,mod19_THBA,mod20_THBA)
THBA_results<-createAicTable(THBA_models)
summary(THBA_results)
capture.output(THBA_results,file="nwhi_THBA.txt")

write.table((THBA_results[["table"]]),file = "nwhi_THBA_AICTable.csv",sep = ",")

THBA.psi.ma<-modAvg(aic.tab=THBA_results,param="psi",index = 1:nrow(THBA_results$table),conf = 0.95,predict = F,global_nwhi)
THBA.p.ma<-modAvg(aic.tab=THBA_results,param="p",index = 1:nrow(THBA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(THBA.psi.ma,file="nwhi_THBA_psi.csv",sep=",")
write.table(THBA.p.ma,file="nwhi_THBA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/THDQ")
getwd()

THDQ_count<-read.csv("THDQ_count.csv")

THDQ_count<-data.frame(THDQ_count,row.names = 1)

THDQ<-createPao(data=THDQ_count,unitcov=hab,survcov=obs)

is.pao(THDQ)

names(THDQ)
class(THDQ)

THDQ$unitcov
THDQ$survcov

mod1_THDQ<-occMod(model=list(psi~1,p~1),data=THDQ,type="so")
mod2_THDQ<-occMod(model=list(psi~Lat,p~1),data=THDQ,type="so")
mod3_THDQ<-occMod(model=list(psi~Long,p~1),data=THDQ,type="so")
mod4_THDQ<-occMod(model=list(psi~Lat+Long,p~1),data=THDQ,type="so")
mod5_THDQ<-occMod(model=list(psi~Hab,p~1),data=THDQ,type="so")
mod6_THDQ<-occMod(model=list(psi~Hab+Depth,p~1),data=THDQ,type="so")
mod7_THDQ<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=THDQ,type="so")
mod8_THDQ<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=THDQ,type="so")
mod9_THDQ<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=THDQ,type="so")
mod10_THDQ<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THDQ,type="so")
mod11_THDQ<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THDQ,type="so")
mod12_THDQ<-occMod(model=list(psi~1,p~Effort),data=THDQ,type="so")
mod13_THDQ<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THDQ,type="so")
mod14_THDQ<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=THDQ,type="so")
mod15_THDQ<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=THDQ,type="so")
mod16_THDQ<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THDQ,type="so")
mod17_THDQ<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=THDQ,type="so")
mod18_THDQ<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THDQ,type="so")
mod19_THDQ<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THDQ,type="so")
mod20_THDQ<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=THDQ,type="so")

THDQ_models<-list(mod1_THDQ,mod2_THDQ,mod3_THDQ,mod4_THDQ,mod5_THDQ,mod6_THDQ,mod7_THDQ,mod8_THDQ,mod9_THDQ,mod10_THDQ,mod11_THDQ,mod12_THDQ,mod13_THDQ,mod14_THDQ,mod15_THDQ,mod16_THDQ,mod17_THDQ,mod18_THDQ,mod19_THDQ,mod20_THDQ)
THDQ_results<-createAicTable(THDQ_models)
summary(THDQ_results)
capture.output(THDQ_results,file="nwhi_THDQ.txt")

write.table((THDQ_results[["table"]]),file = "nwhi_THDQ_AICTable.csv",sep = ",")

THDQ.psi.ma<-modAvg(aic.tab=THDQ_results,param="psi",index = 1:nrow(THDQ_results$table),conf = 0.95,predict = F,global_nwhi)
THDQ.p.ma<-modAvg(aic.tab=THDQ_results,param="p",index = 1:nrow(THDQ_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(THDQ.psi.ma,file="nwhi_THDQ_psi.csv",sep=",")
write.table(THDQ.p.ma,file="nwhi_THDQ_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/THDU")
getwd()

THDU_count<-read.csv("THDU_count.csv")

THDU_count<-data.frame(THDU_count,row.names = 1)

THDU<-createPao(data=THDU_count,unitcov=hab,survcov=obs)

is.pao(THDU)

names(THDU)
class(THDU)

THDU$unitcov
THDU$survcov

mod1_THDU<-occMod(model=list(psi~1,p~1),data=THDU,type="so")
mod2_THDU<-occMod(model=list(psi~Lat,p~1),data=THDU,type="so")
mod3_THDU<-occMod(model=list(psi~Long,p~1),data=THDU,type="so")
mod4_THDU<-occMod(model=list(psi~Lat+Long,p~1),data=THDU,type="so")
mod5_THDU<-occMod(model=list(psi~Hab,p~1),data=THDU,type="so")
mod6_THDU<-occMod(model=list(psi~Hab+Depth,p~1),data=THDU,type="so")
mod7_THDU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=THDU,type="so")
mod8_THDU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=THDU,type="so")
mod9_THDU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=THDU,type="so")
mod10_THDU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THDU,type="so")
mod11_THDU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THDU,type="so")
mod12_THDU<-occMod(model=list(psi~1,p~Effort),data=THDU,type="so")
mod13_THDU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THDU,type="so")
mod14_THDU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=THDU,type="so")
mod15_THDU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=THDU,type="so")
mod16_THDU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THDU,type="so")
mod17_THDU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=THDU,type="so")
mod18_THDU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THDU,type="so")
mod19_THDU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THDU,type="so")
mod20_THDU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=THDU,type="so")

THDU_models<-list(mod1_THDU,mod2_THDU,mod3_THDU,mod4_THDU,mod5_THDU,mod6_THDU,mod7_THDU,mod8_THDU,mod9_THDU,mod10_THDU,mod11_THDU,mod12_THDU,mod13_THDU,mod14_THDU,mod15_THDU,mod16_THDU,mod17_THDU,mod18_THDU,mod19_THDU,mod20_THDU)
THDU_results<-createAicTable(THDU_models)
summary(THDU_results)
capture.output(THDU_results,file="nwhi_THDU.txt")

write.table((THDU_results[["table"]]),file = "nwhi_THDU_AICTable.csv",sep = ",")

THDU.psi.ma<-modAvg(aic.tab=THDU_results,param="psi",index = 1:nrow(THDU_results$table),conf = 0.95,predict = F,global_nwhi)
THDU.p.ma<-modAvg(aic.tab=THDU_results,param="p",index = 1:nrow(THDU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(THDU.psi.ma,file="nwhi_THDU_psi.csv",sep=",")
write.table(THDU.p.ma,file="nwhi_THDU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/THLU")
getwd()

THLU_count<-read.csv("THLU_count.csv")

THLU_count<-data.frame(THLU_count,row.names = 1)

THLU<-createPao(data=THLU_count,unitcov=hab,survcov=obs)

is.pao(THLU)

names(THLU)
class(THLU)

THLU$unitcov
THLU$survcov

mod1_THLU<-occMod(model=list(psi~1,p~1),data=THLU,type="so")
mod2_THLU<-occMod(model=list(psi~Lat,p~1),data=THLU,type="so")
mod3_THLU<-occMod(model=list(psi~Long,p~1),data=THLU,type="so")
mod4_THLU<-occMod(model=list(psi~Lat+Long,p~1),data=THLU,type="so")
mod5_THLU<-occMod(model=list(psi~Hab,p~1),data=THLU,type="so")
mod6_THLU<-occMod(model=list(psi~Hab+Depth,p~1),data=THLU,type="so")
mod7_THLU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=THLU,type="so")
mod8_THLU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=THLU,type="so")
mod9_THLU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=THLU,type="so")
mod10_THLU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THLU,type="so")
mod11_THLU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THLU,type="so")
mod12_THLU<-occMod(model=list(psi~1,p~Effort),data=THLU,type="so")
mod13_THLU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THLU,type="so")
mod14_THLU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=THLU,type="so")
mod15_THLU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=THLU,type="so")
mod16_THLU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THLU,type="so")
mod17_THLU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=THLU,type="so")
mod18_THLU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THLU,type="so")
mod19_THLU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THLU,type="so")
mod20_THLU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=THLU,type="so")

THLU_models<-list(mod1_THLU,mod2_THLU,mod3_THLU,mod4_THLU,mod5_THLU,mod6_THLU,mod7_THLU,mod8_THLU,mod9_THLU,mod10_THLU,mod11_THLU,mod12_THLU,mod13_THLU,mod14_THLU,mod15_THLU,mod16_THLU,mod17_THLU,mod18_THLU,mod19_THLU,mod20_THLU)
THLU_results<-createAicTable(THLU_models)
summary(THLU_results)
capture.output(THLU_results,file="nwhi_THLU.txt")

write.table((THLU_results[["table"]]),file = "nwhi_THLU_AICTable.csv",sep = ",")

THLU.psi.ma<-modAvg(aic.tab=THLU_results,param="psi",index = 1:nrow(THLU_results$table),conf = 0.95,predict = F,global_nwhi)
THLU.p.ma<-modAvg(aic.tab=THLU_results,param="p",index = 1:nrow(THLU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(THLU.psi.ma,file="nwhi_THLU_psi.csv",sep=",")
write.table(THLU.p.ma,file="nwhi_THLU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/THPU")
getwd()

THPU_count<-read.csv("THPU_count.csv")

THPU_count<-data.frame(THPU_count,row.names = 1)

THPU<-createPao(data=THPU_count,unitcov=hab,survcov=obs)

is.pao(THPU)

names(THPU)
class(THPU)

THPU$unitcov
THPU$survcov

mod1_THPU<-occMod(model=list(psi~1,p~1),data=THPU,type="so")
mod2_THPU<-occMod(model=list(psi~Lat,p~1),data=THPU,type="so")
mod3_THPU<-occMod(model=list(psi~Long,p~1),data=THPU,type="so")
mod4_THPU<-occMod(model=list(psi~Lat+Long,p~1),data=THPU,type="so")
mod5_THPU<-occMod(model=list(psi~Hab,p~1),data=THPU,type="so")
mod6_THPU<-occMod(model=list(psi~Hab+Depth,p~1),data=THPU,type="so")
mod7_THPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=THPU,type="so")
mod8_THPU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=THPU,type="so")
mod9_THPU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=THPU,type="so")
mod10_THPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THPU,type="so")
mod11_THPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THPU,type="so")
mod12_THPU<-occMod(model=list(psi~1,p~Effort),data=THPU,type="so")
mod13_THPU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THPU,type="so")
mod14_THPU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=THPU,type="so")
mod15_THPU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=THPU,type="so")
mod16_THPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THPU,type="so")
mod17_THPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=THPU,type="so")
mod18_THPU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THPU,type="so")
mod19_THPU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THPU,type="so")
mod20_THPU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=THPU,type="so")

THPU_models<-list(mod1_THPU,mod2_THPU,mod3_THPU,mod4_THPU,mod5_THPU,mod6_THPU,mod7_THPU,mod8_THPU,mod9_THPU,mod10_THPU,mod11_THPU,mod12_THPU,mod13_THPU,mod14_THPU,mod15_THPU,mod16_THPU,mod17_THPU,mod18_THPU,mod19_THPU,mod20_THPU)
THPU_results<-createAicTable(THPU_models)
summary(THPU_results)
capture.output(THPU_results,file="nwhi_THPU.txt")

write.table((THPU_results[["table"]]),file = "nwhi_THPU_AICTable.csv",sep = ",")

THPU.psi.ma<-modAvg(aic.tab=THPU_results,param="psi",index = 1:nrow(THPU_results$table),conf = 0.95,predict = F,global_nwhi)
THPU.p.ma<-modAvg(aic.tab=THPU_results,param="p",index = 1:nrow(THPU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(THPU.psi.ma,file="nwhi_THPU_psi.csv",sep=",")
write.table(THPU.p.ma,file="nwhi_THPU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/THQU")
getwd()

THQU_count<-read.csv("THQU_count.csv")

THQU_count<-data.frame(THQU_count,row.names = 1)

THQU<-createPao(data=THQU_count,unitcov=hab,survcov=obs)

is.pao(THQU)

names(THQU)
class(THQU)

THQU$unitcov
THQU$survcov

mod1_THQU<-occMod(model=list(psi~1,p~1),data=THQU,type="so")
mod2_THQU<-occMod(model=list(psi~Lat,p~1),data=THQU,type="so")
mod3_THQU<-occMod(model=list(psi~Long,p~1),data=THQU,type="so")
mod4_THQU<-occMod(model=list(psi~Lat+Long,p~1),data=THQU,type="so")
mod5_THQU<-occMod(model=list(psi~Hab,p~1),data=THQU,type="so")
mod6_THQU<-occMod(model=list(psi~Hab+Depth,p~1),data=THQU,type="so")
mod7_THQU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=THQU,type="so")
mod8_THQU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=THQU,type="so")
mod9_THQU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=THQU,type="so")
mod10_THQU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THQU,type="so")
mod11_THQU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THQU,type="so")
mod12_THQU<-occMod(model=list(psi~1,p~Effort),data=THQU,type="so")
mod13_THQU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THQU,type="so")
mod14_THQU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=THQU,type="so")
mod15_THQU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=THQU,type="so")
mod16_THQU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THQU,type="so")
mod17_THQU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=THQU,type="so")
mod18_THQU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THQU,type="so")
mod19_THQU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THQU,type="so")
mod20_THQU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=THQU,type="so")

THQU_models<-list(mod1_THQU,mod2_THQU,mod3_THQU,mod4_THQU,mod5_THQU,mod6_THQU,mod7_THQU,mod8_THQU,mod9_THQU,mod10_THQU,mod11_THQU,mod12_THQU,mod13_THQU,mod14_THQU,mod15_THQU,mod16_THQU,mod17_THQU,mod18_THQU,mod19_THQU,mod20_THQU)
THQU_results<-createAicTable(THQU_models)
summary(THQU_results)
capture.output(THQU_results,file="nwhi_THQU.txt")

write.table((THQU_results[["table"]]),file = "nwhi_THQU_AICTable.csv",sep = ",")

THQU.psi.ma<-modAvg(aic.tab=THQU_results,param="psi",index = 1:nrow(THQU_results$table),conf = 0.95,predict = F,global_nwhi)
THQU.p.ma<-modAvg(aic.tab=THQU_results,param="p",index = 1:nrow(THQU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(THQU.psi.ma,file="nwhi_THQU_psi.csv",sep=",")
write.table(THQU.p.ma,file="nwhi_THQU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/THTR")
getwd()

THTR_count<-read.csv("THTR_count.csv")

THTR_count<-data.frame(THTR_count,row.names = 1)

THTR<-createPao(data=THTR_count,unitcov=hab,survcov=obs)

is.pao(THTR)

names(THTR)
class(THTR)

THTR$unitcov
THTR$survcov

mod1_THTR<-occMod(model=list(psi~1,p~1),data=THTR,type="so")
mod2_THTR<-occMod(model=list(psi~Lat,p~1),data=THTR,type="so")
mod3_THTR<-occMod(model=list(psi~Long,p~1),data=THTR,type="so")
mod4_THTR<-occMod(model=list(psi~Lat+Long,p~1),data=THTR,type="so")
mod5_THTR<-occMod(model=list(psi~Hab,p~1),data=THTR,type="so")
mod6_THTR<-occMod(model=list(psi~Hab+Depth,p~1),data=THTR,type="so")
mod7_THTR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=THTR,type="so")
mod8_THTR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=THTR,type="so")
mod9_THTR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=THTR,type="so")
mod10_THTR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THTR,type="so")
mod11_THTR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THTR,type="so")
mod12_THTR<-occMod(model=list(psi~1,p~Effort),data=THTR,type="so")
mod13_THTR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THTR,type="so")
mod14_THTR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=THTR,type="so")
mod15_THTR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=THTR,type="so")
mod16_THTR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=THTR,type="so")
mod17_THTR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=THTR,type="so")
mod18_THTR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=THTR,type="so")
mod19_THTR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=THTR,type="so")
mod20_THTR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=THTR,type="so")

THTR_models<-list(mod1_THTR,mod2_THTR,mod3_THTR,mod4_THTR,mod5_THTR,mod6_THTR,mod7_THTR,mod8_THTR,mod9_THTR,mod10_THTR,mod11_THTR,mod12_THTR,mod13_THTR,mod14_THTR,mod15_THTR,mod16_THTR,mod17_THTR,mod18_THTR,mod19_THTR,mod20_THTR)
THTR_results<-createAicTable(THTR_models)
summary(THTR_results)
capture.output(THTR_results,file="nwhi_THTR.txt")

write.table((THTR_results[["table"]]),file = "nwhi_THTR_AICTable.csv",sep = ",")

THTR.psi.ma<-modAvg(aic.tab=THTR_results,param="psi",index = 1:nrow(THTR_results$table),conf = 0.95,predict = F,global_nwhi)
THTR.p.ma<-modAvg(aic.tab=THTR_results,param="p",index = 1:nrow(THTR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(THTR.psi.ma,file="nwhi_THTR_psi.csv",sep=",")
write.table(THTR.p.ma,file="nwhi_THTR_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/TROB")
getwd()

TROB_count<-read.csv("TROB_count.csv")

TROB_count<-data.frame(TROB_count,row.names = 1)

TROB<-createPao(data=TROB_count,unitcov=hab,survcov=obs)

is.pao(TROB)

names(TROB)
class(TROB)

TROB$unitcov
TROB$survcov

mod1_TROB<-occMod(model=list(psi~1,p~1),data=TROB,type="so")
mod2_TROB<-occMod(model=list(psi~Lat,p~1),data=TROB,type="so")
mod3_TROB<-occMod(model=list(psi~Long,p~1),data=TROB,type="so")
mod4_TROB<-occMod(model=list(psi~Lat+Long,p~1),data=TROB,type="so")
mod5_TROB<-occMod(model=list(psi~Hab,p~1),data=TROB,type="so")
mod6_TROB<-occMod(model=list(psi~Hab+Depth,p~1),data=TROB,type="so")
mod7_TROB<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=TROB,type="so")
mod8_TROB<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=TROB,type="so")
mod9_TROB<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=TROB,type="so")
mod10_TROB<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=TROB,type="so")
mod11_TROB<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=TROB,type="so")
mod12_TROB<-occMod(model=list(psi~1,p~Effort),data=TROB,type="so")
mod13_TROB<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=TROB,type="so")
mod14_TROB<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=TROB,type="so")
mod15_TROB<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=TROB,type="so")
mod16_TROB<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=TROB,type="so")
mod17_TROB<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=TROB,type="so")
mod18_TROB<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=TROB,type="so")
mod19_TROB<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=TROB,type="so")
mod20_TROB<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=TROB,type="so")

TROB_models<-list(mod1_TROB,mod2_TROB,mod3_TROB,mod4_TROB,mod5_TROB,mod6_TROB,mod7_TROB,mod8_TROB,mod9_TROB,mod10_TROB,mod11_TROB,mod12_TROB,mod13_TROB,mod14_TROB,mod15_TROB,mod16_TROB,mod17_TROB,mod18_TROB,mod19_TROB,mod20_TROB)
TROB_results<-createAicTable(TROB_models)
summary(TROB_results)
capture.output(TROB_results,file="nwhi_TROB.txt")

write.table((TROB_results[["table"]]),file = "nwhi_TROB_AICTable.csv",sep = ",")

TROB.psi.ma<-modAvg(aic.tab=TROB_results,param="psi",index = 1:nrow(TROB_results$table),conf = 0.95,predict = F,global_nwhi)
TROB.p.ma<-modAvg(aic.tab=TROB_results,param="p",index = 1:nrow(TROB_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(TROB.psi.ma,file="nwhi_TROB_psi.csv",sep=",")
write.table(TROB.p.ma,file="nwhi_TROB_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/TUNA")
getwd()

TUNA_count<-read.csv("TUNA_count.csv")

TUNA_count<-data.frame(TUNA_count,row.names = 1)

TUNA<-createPao(data=TUNA_count,unitcov=hab,survcov=obs)

is.pao(TUNA)

names(TUNA)
class(TUNA)

TUNA$unitcov
TUNA$survcov

mod1_TUNA<-occMod(model=list(psi~1,p~1),data=TUNA,type="so")
mod2_TUNA<-occMod(model=list(psi~Lat,p~1),data=TUNA,type="so")
mod3_TUNA<-occMod(model=list(psi~Long,p~1),data=TUNA,type="so")
mod4_TUNA<-occMod(model=list(psi~Lat+Long,p~1),data=TUNA,type="so")
mod5_TUNA<-occMod(model=list(psi~Hab,p~1),data=TUNA,type="so")
mod6_TUNA<-occMod(model=list(psi~Hab+Depth,p~1),data=TUNA,type="so")
mod7_TUNA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=TUNA,type="so")
mod8_TUNA<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=TUNA,type="so")
mod9_TUNA<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=TUNA,type="so")
mod10_TUNA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=TUNA,type="so")
mod11_TUNA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=TUNA,type="so")
mod12_TUNA<-occMod(model=list(psi~1,p~Effort),data=TUNA,type="so")
mod13_TUNA<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=TUNA,type="so")
mod14_TUNA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=TUNA,type="so")
mod15_TUNA<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=TUNA,type="so")
mod16_TUNA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=TUNA,type="so")
mod17_TUNA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=TUNA,type="so")
mod18_TUNA<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=TUNA,type="so")
mod19_TUNA<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=TUNA,type="so")
mod20_TUNA<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=TUNA,type="so")

TUNA_models<-list(mod1_TUNA,mod2_TUNA,mod3_TUNA,mod4_TUNA,mod5_TUNA,mod6_TUNA,mod7_TUNA,mod8_TUNA,mod9_TUNA,mod10_TUNA,mod11_TUNA,mod12_TUNA,mod13_TUNA,mod14_TUNA,mod15_TUNA,mod16_TUNA,mod17_TUNA,mod18_TUNA,mod19_TUNA,mod20_TUNA)
TUNA_results<-createAicTable(TUNA_models)
summary(TUNA_results)
capture.output(TUNA_results,file="nwhi_TUNA.txt")

write.table((TUNA_results[["table"]]),file = "nwhi_TUNA_AICTable.csv",sep = ",")

TUNA.psi.ma<-modAvg(aic.tab=TUNA_results,param="psi",index = 1:nrow(TUNA_results$table),conf = 0.95,predict = F,global_nwhi)
TUNA.p.ma<-modAvg(aic.tab=TUNA_results,param="p",index = 1:nrow(TUNA_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(TUNA.psi.ma,file="nwhi_TUNA_psi.csv",sep=",")
write.table(TUNA.p.ma,file="nwhi_TUNA_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/TYCR")
getwd()

TYCR_count<-read.csv("TYCR_count.csv")

TYCR_count<-data.frame(TYCR_count,row.names = 1)

TYCR<-createPao(data=TYCR_count,unitcov=hab,survcov=obs)

is.pao(TYCR)

names(TYCR)
class(TYCR)

TYCR$unitcov
TYCR$survcov

mod1_TYCR<-occMod(model=list(psi~1,p~1),data=TYCR,type="so")
mod2_TYCR<-occMod(model=list(psi~Lat,p~1),data=TYCR,type="so")
mod3_TYCR<-occMod(model=list(psi~Long,p~1),data=TYCR,type="so")
mod4_TYCR<-occMod(model=list(psi~Lat+Long,p~1),data=TYCR,type="so")
mod5_TYCR<-occMod(model=list(psi~Hab,p~1),data=TYCR,type="so")
mod6_TYCR<-occMod(model=list(psi~Hab+Depth,p~1),data=TYCR,type="so")
mod7_TYCR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=TYCR,type="so")
mod8_TYCR<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=TYCR,type="so")
mod9_TYCR<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=TYCR,type="so")
mod10_TYCR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=TYCR,type="so")
mod11_TYCR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=TYCR,type="so")
mod12_TYCR<-occMod(model=list(psi~1,p~Effort),data=TYCR,type="so")
mod13_TYCR<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=TYCR,type="so")
mod14_TYCR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=TYCR,type="so")
mod15_TYCR<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=TYCR,type="so")
mod16_TYCR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=TYCR,type="so")
mod17_TYCR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=TYCR,type="so")
mod18_TYCR<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=TYCR,type="so")
mod19_TYCR<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=TYCR,type="so")
mod20_TYCR<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=TYCR,type="so")

TYCR_models<-list(mod1_TYCR,mod2_TYCR,mod3_TYCR,mod4_TYCR,mod5_TYCR,mod6_TYCR,mod7_TYCR,mod8_TYCR,mod9_TYCR,mod10_TYCR,mod11_TYCR,mod12_TYCR,mod13_TYCR,mod14_TYCR,mod15_TYCR,mod16_TYCR,mod17_TYCR,mod18_TYCR,mod19_TYCR,mod20_TYCR)
TYCR_results<-createAicTable(TYCR_models)
summary(TYCR_results)
capture.output(TYCR_results,file="nwhi_TYCR.txt")

write.table((TYCR_results[["table"]]),file = "nwhi_TYCR_AICTable.csv",sep = ",")

TYCR.psi.ma<-modAvg(aic.tab=TYCR_results,param="psi",index = 1:nrow(TYCR_results$table),conf = 0.95,predict = F,global_nwhi)
TYCR.p.ma<-modAvg(aic.tab=TYCR_results,param="p",index = 1:nrow(TYCR_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(TYCR.psi.ma,file="nwhi_TYCR_psi.csv",sep=",")
write.table(TYCR.p.ma,file="nwhi_TYCR_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/WRAS")
getwd()

WRAS_count<-read.csv("WRAS_count.csv")

WRAS_count<-data.frame(WRAS_count,row.names = 1)

WRAS<-createPao(data=WRAS_count,unitcov=hab,survcov=obs)

is.pao(WRAS)

names(WRAS)
class(WRAS)

WRAS$unitcov
WRAS$survcov

mod1_WRAS<-occMod(model=list(psi~1,p~1),data=WRAS,type="so")
mod2_WRAS<-occMod(model=list(psi~Lat,p~1),data=WRAS,type="so")
mod3_WRAS<-occMod(model=list(psi~Long,p~1),data=WRAS,type="so")
mod4_WRAS<-occMod(model=list(psi~Lat+Long,p~1),data=WRAS,type="so")
mod5_WRAS<-occMod(model=list(psi~Hab,p~1),data=WRAS,type="so")
mod6_WRAS<-occMod(model=list(psi~Hab+Depth,p~1),data=WRAS,type="so")
mod7_WRAS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=WRAS,type="so")
mod8_WRAS<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=WRAS,type="so")
mod9_WRAS<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=WRAS,type="so")
mod10_WRAS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=WRAS,type="so")
mod11_WRAS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=WRAS,type="so")
mod12_WRAS<-occMod(model=list(psi~1,p~Effort),data=WRAS,type="so")
mod13_WRAS<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=WRAS,type="so")
mod14_WRAS<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=WRAS,type="so")
mod15_WRAS<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=WRAS,type="so")
mod16_WRAS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=WRAS,type="so")
mod17_WRAS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=WRAS,type="so")
mod18_WRAS<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=WRAS,type="so")
mod19_WRAS<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=WRAS,type="so")
mod20_WRAS<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=WRAS,type="so")

WRAS_models<-list(mod1_WRAS,mod2_WRAS,mod3_WRAS,mod4_WRAS,mod5_WRAS,mod6_WRAS,mod7_WRAS,mod8_WRAS,mod9_WRAS,mod10_WRAS,mod11_WRAS,mod12_WRAS,mod13_WRAS,mod14_WRAS,mod15_WRAS,mod16_WRAS,mod17_WRAS,mod18_WRAS,mod19_WRAS,mod20_WRAS)
WRAS_results<-createAicTable(WRAS_models)
summary(WRAS_results)
capture.output(WRAS_results,file="nwhi_WRAS.txt")

write.table((WRAS_results[["table"]]),file = "nwhi_WRAS_AICTable.csv",sep = ",")

WRAS.psi.ma<-modAvg(aic.tab=WRAS_results,param="psi",index = 1:nrow(WRAS_results$table),conf = 0.95,predict = F,global_nwhi)
WRAS.p.ma<-modAvg(aic.tab=WRAS_results,param="p",index = 1:nrow(WRAS_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(WRAS.psi.ma,file="nwhi_WRAS_psi.csv",sep=",")
write.table(WRAS.p.ma,file="nwhi_WRAS_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/XAAU")
getwd()

XAAU_count<-read.csv("XAAU_count.csv")

XAAU_count<-data.frame(XAAU_count,row.names = 1)

XAAU<-createPao(data=XAAU_count,unitcov=hab,survcov=obs)

is.pao(XAAU)

names(XAAU)
class(XAAU)

XAAU$unitcov
XAAU$survcov

mod1_XAAU<-occMod(model=list(psi~1,p~1),data=XAAU,type="so")
mod2_XAAU<-occMod(model=list(psi~Lat,p~1),data=XAAU,type="so")
mod3_XAAU<-occMod(model=list(psi~Long,p~1),data=XAAU,type="so")
mod4_XAAU<-occMod(model=list(psi~Lat+Long,p~1),data=XAAU,type="so")
mod5_XAAU<-occMod(model=list(psi~Hab,p~1),data=XAAU,type="so")
mod6_XAAU<-occMod(model=list(psi~Hab+Depth,p~1),data=XAAU,type="so")
mod7_XAAU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=XAAU,type="so")
mod8_XAAU<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=XAAU,type="so")
mod9_XAAU<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=XAAU,type="so")
mod10_XAAU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=XAAU,type="so")
mod11_XAAU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=XAAU,type="so")
mod12_XAAU<-occMod(model=list(psi~1,p~Effort),data=XAAU,type="so")
mod13_XAAU<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=XAAU,type="so")
mod14_XAAU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=XAAU,type="so")
mod15_XAAU<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=XAAU,type="so")
mod16_XAAU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=XAAU,type="so")
mod17_XAAU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=XAAU,type="so")
mod18_XAAU<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=XAAU,type="so")
mod19_XAAU<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=XAAU,type="so")
mod20_XAAU<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=XAAU,type="so")

XAAU_models<-list(mod1_XAAU,mod2_XAAU,mod3_XAAU,mod4_XAAU,mod5_XAAU,mod6_XAAU,mod7_XAAU,mod8_XAAU,mod9_XAAU,mod10_XAAU,mod11_XAAU,mod12_XAAU,mod13_XAAU,mod14_XAAU,mod15_XAAU,mod16_XAAU,mod17_XAAU,mod18_XAAU,mod19_XAAU,mod20_XAAU)
XAAU_results<-createAicTable(XAAU_models)
summary(XAAU_results)
capture.output(XAAU_results,file="nwhi_XAAU.txt")

write.table((XAAU_results[["table"]]),file = "nwhi_XAAU_AICTable.csv",sep = ",")

XAAU.psi.ma<-modAvg(aic.tab=XAAU_results,param="psi",index = 1:nrow(XAAU_results$table),conf = 0.95,predict = F,global_nwhi)
XAAU.p.ma<-modAvg(aic.tab=XAAU_results,param="p",index = 1:nrow(XAAU_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(XAAU.psi.ma,file="nwhi_XAAU_psi.csv",sep=",")
write.table(XAAU.p.ma,file="nwhi_XAAU_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/XAME")
getwd()

XAME_count<-read.csv("XAME_count.csv")

XAME_count<-data.frame(XAME_count,row.names = 1)

XAME<-createPao(data=XAME_count,unitcov=hab,survcov=obs)

is.pao(XAME)

names(XAME)
class(XAME)

XAME$unitcov
XAME$survcov

mod1_XAME<-occMod(model=list(psi~1,p~1),data=XAME,type="so")
mod2_XAME<-occMod(model=list(psi~Lat,p~1),data=XAME,type="so")
mod3_XAME<-occMod(model=list(psi~Long,p~1),data=XAME,type="so")
mod4_XAME<-occMod(model=list(psi~Lat+Long,p~1),data=XAME,type="so")
mod5_XAME<-occMod(model=list(psi~Hab,p~1),data=XAME,type="so")
mod6_XAME<-occMod(model=list(psi~Hab+Depth,p~1),data=XAME,type="so")
mod7_XAME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=XAME,type="so")
mod8_XAME<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=XAME,type="so")
mod9_XAME<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=XAME,type="so")
mod10_XAME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=XAME,type="so")
mod11_XAME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=XAME,type="so")
mod12_XAME<-occMod(model=list(psi~1,p~Effort),data=XAME,type="so")
mod13_XAME<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=XAME,type="so")
mod14_XAME<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=XAME,type="so")
mod15_XAME<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=XAME,type="so")
mod16_XAME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=XAME,type="so")
mod17_XAME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=XAME,type="so")
mod18_XAME<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=XAME,type="so")
mod19_XAME<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=XAME,type="so")
mod20_XAME<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=XAME,type="so")

XAME_models<-list(mod1_XAME,mod2_XAME,mod3_XAME,mod4_XAME,mod5_XAME,mod6_XAME,mod7_XAME,mod8_XAME,mod9_XAME,mod10_XAME,mod11_XAME,mod12_XAME,mod13_XAME,mod14_XAME,mod15_XAME,mod16_XAME,mod17_XAME,mod18_XAME,mod19_XAME,mod20_XAME)
XAME_results<-createAicTable(XAME_models)
summary(XAME_results)
capture.output(XAME_results,file="nwhi_XAME.txt")

write.table((XAME_results[["table"]]),file = "nwhi_XAME_AICTable.csv",sep = ",")

XAME.psi.ma<-modAvg(aic.tab=XAME_results,param="psi",index = 1:nrow(XAME_results$table),conf = 0.95,predict = F,global_nwhi)
XAME.p.ma<-modAvg(aic.tab=XAME_results,param="p",index = 1:nrow(XAME_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(XAME.psi.ma,file="nwhi_XAME_psi.csv",sep=",")
write.table(XAME.p.ma,file="nwhi_XAME_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ZACO")
getwd()

ZACO_count<-read.csv("ZACO_count.csv")

ZACO_count<-data.frame(ZACO_count,row.names = 1)

ZACO<-createPao(data=ZACO_count,unitcov=hab,survcov=obs)

is.pao(ZACO)

names(ZACO)
class(ZACO)

ZACO$unitcov
ZACO$survcov

mod1_ZACO<-occMod(model=list(psi~1,p~1),data=ZACO,type="so")
mod2_ZACO<-occMod(model=list(psi~Lat,p~1),data=ZACO,type="so")
mod3_ZACO<-occMod(model=list(psi~Long,p~1),data=ZACO,type="so")
mod4_ZACO<-occMod(model=list(psi~Lat+Long,p~1),data=ZACO,type="so")
mod5_ZACO<-occMod(model=list(psi~Hab,p~1),data=ZACO,type="so")
mod6_ZACO<-occMod(model=list(psi~Hab+Depth,p~1),data=ZACO,type="so")
mod7_ZACO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ZACO,type="so")
mod8_ZACO<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ZACO,type="so")
mod9_ZACO<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ZACO,type="so")
mod10_ZACO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ZACO,type="so")
mod11_ZACO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ZACO,type="so")
mod12_ZACO<-occMod(model=list(psi~1,p~Effort),data=ZACO,type="so")
mod13_ZACO<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ZACO,type="so")
mod14_ZACO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ZACO,type="so")
mod15_ZACO<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ZACO,type="so")
mod16_ZACO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ZACO,type="so")
mod17_ZACO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ZACO,type="so")
mod18_ZACO<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ZACO,type="so")
mod19_ZACO<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ZACO,type="so")
mod20_ZACO<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ZACO,type="so")

ZACO_models<-list(mod1_ZACO,mod2_ZACO,mod3_ZACO,mod4_ZACO,mod5_ZACO,mod6_ZACO,mod7_ZACO,mod8_ZACO,mod9_ZACO,mod10_ZACO,mod11_ZACO,mod12_ZACO,mod13_ZACO,mod14_ZACO,mod15_ZACO,mod16_ZACO,mod17_ZACO,mod18_ZACO,mod19_ZACO,mod20_ZACO)
ZACO_results<-createAicTable(ZACO_models)
summary(ZACO_results)
capture.output(ZACO_results,file="nwhi_ZACO.txt")

write.table((ZACO_results[["table"]]),file = "nwhi_ZACO_AICTable.csv",sep = ",")

ZACO.psi.ma<-modAvg(aic.tab=ZACO_results,param="psi",index = 1:nrow(ZACO_results$table),conf = 0.95,predict = F,global_nwhi)
ZACO.p.ma<-modAvg(aic.tab=ZACO_results,param="p",index = 1:nrow(ZACO_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ZACO.psi.ma,file="nwhi_ZACO_psi.csv",sep=",")
write.table(ZACO.p.ma,file="nwhi_ZACO_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ZEFL")
getwd()

ZEFL_count<-read.csv("ZEFL_count.csv")

ZEFL_count<-data.frame(ZEFL_count,row.names = 1)

ZEFL<-createPao(data=ZEFL_count,unitcov=hab,survcov=obs)

is.pao(ZEFL)

names(ZEFL)
class(ZEFL)

ZEFL$unitcov
ZEFL$survcov

mod1_ZEFL<-occMod(model=list(psi~1,p~1),data=ZEFL,type="so")
mod2_ZEFL<-occMod(model=list(psi~Lat,p~1),data=ZEFL,type="so")
mod3_ZEFL<-occMod(model=list(psi~Long,p~1),data=ZEFL,type="so")
mod4_ZEFL<-occMod(model=list(psi~Lat+Long,p~1),data=ZEFL,type="so")
mod5_ZEFL<-occMod(model=list(psi~Hab,p~1),data=ZEFL,type="so")
mod6_ZEFL<-occMod(model=list(psi~Hab+Depth,p~1),data=ZEFL,type="so")
mod7_ZEFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ZEFL,type="so")
mod8_ZEFL<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ZEFL,type="so")
mod9_ZEFL<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ZEFL,type="so")
mod10_ZEFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ZEFL,type="so")
mod11_ZEFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ZEFL,type="so")
mod12_ZEFL<-occMod(model=list(psi~1,p~Effort),data=ZEFL,type="so")
mod13_ZEFL<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ZEFL,type="so")
mod14_ZEFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ZEFL,type="so")
mod15_ZEFL<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ZEFL,type="so")
mod16_ZEFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ZEFL,type="so")
mod17_ZEFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ZEFL,type="so")
mod18_ZEFL<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ZEFL,type="so")
mod19_ZEFL<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ZEFL,type="so")
mod20_ZEFL<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ZEFL,type="so")

ZEFL_models<-list(mod1_ZEFL,mod2_ZEFL,mod3_ZEFL,mod4_ZEFL,mod5_ZEFL,mod6_ZEFL,mod7_ZEFL,mod8_ZEFL,mod9_ZEFL,mod10_ZEFL,mod11_ZEFL,mod12_ZEFL,mod13_ZEFL,mod14_ZEFL,mod15_ZEFL,mod16_ZEFL,mod17_ZEFL,mod18_ZEFL,mod19_ZEFL,mod20_ZEFL)
ZEFL_results<-createAicTable(ZEFL_models)
summary(ZEFL_results)
capture.output(ZEFL_results,file="nwhi_ZEFL.txt")

write.table((ZEFL_results[["table"]]),file = "nwhi_ZEFL_AICTable.csv",sep = ",")

ZEFL.psi.ma<-modAvg(aic.tab=ZEFL_results,param="psi",index = 1:nrow(ZEFL_results$table),conf = 0.95,predict = F,global_nwhi)
ZEFL.p.ma<-modAvg(aic.tab=ZEFL_results,param="p",index = 1:nrow(ZEFL_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ZEFL.psi.ma,file="nwhi_ZEFL_psi.csv",sep=",")
write.table(ZEFL.p.ma,file="nwhi_ZEFL_p.csv",sep=",")

#####################################################################################################################################################################################################################################

setwd("C:/Users/suare/Desktop/Occupation Modeling/Species/NWHI_Species/ZEVE")
getwd()

ZEVE_count<-read.csv("ZEVE_count.csv")

ZEVE_count<-data.frame(ZEVE_count,row.names = 1)

ZEVE<-createPao(data=ZEVE_count,unitcov=hab,survcov=obs)

is.pao(ZEVE)

names(ZEVE)
class(ZEVE)

ZEVE$unitcov
ZEVE$survcov

mod1_ZEVE<-occMod(model=list(psi~1,p~1),data=ZEVE,type="so")
mod2_ZEVE<-occMod(model=list(psi~Lat,p~1),data=ZEVE,type="so")
mod3_ZEVE<-occMod(model=list(psi~Long,p~1),data=ZEVE,type="so")
mod4_ZEVE<-occMod(model=list(psi~Lat+Long,p~1),data=ZEVE,type="so")
mod5_ZEVE<-occMod(model=list(psi~Hab,p~1),data=ZEVE,type="so")
mod6_ZEVE<-occMod(model=list(psi~Hab+Depth,p~1),data=ZEVE,type="so")
mod7_ZEVE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~1),data=ZEVE,type="so")
mod8_ZEVE<-occMod(model=list(psi~1,p~HC+MA+CCA+SAND+OTHER),data=ZEVE,type="so")
mod9_ZEVE<-occMod(model=list(psi~1,p~D1_exp+D2_exp),data=ZEVE,type="so")
mod10_ZEVE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ZEVE,type="so")
mod11_ZEVE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ZEVE,type="so")
mod12_ZEVE<-occMod(model=list(psi~1,p~Effort),data=ZEVE,type="so")
mod13_ZEVE<-occMod(model=list(psi~1,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ZEVE,type="so")
mod14_ZEVE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+Effort),data=ZEVE,type="so")
mod15_ZEVE<-occMod(model=list(psi~Lat+Long+Depth,p~D1_exp+D2_exp+Effort),data=ZEVE,type="so")
mod16_ZEVE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp),data=ZEVE,type="so")
mod17_ZEVE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~Effort),data=ZEVE,type="so")
mod18_ZEVE<-occMod(model=list(psi~Lat+Long+Hab,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort),data=ZEVE,type="so")
mod19_ZEVE<-occMod(model=list(psi~Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER),data=ZEVE,type="so")
mod20_ZEVE<-occMod(model=list(psi~Lat+Long+Hab+Depth,p~D1_HC+D1_MA+D1_CCA+D1_SAND+D1_OTHER+D2_HC+D2_MA+D2_CCA+D2_SAND+D2_OTHER+D1_exp+D2_exp+Effort+HC+MA+CCA+SAND+OTHER),data=ZEVE,type="so")

ZEVE_models<-list(mod1_ZEVE,mod2_ZEVE,mod3_ZEVE,mod4_ZEVE,mod5_ZEVE,mod6_ZEVE,mod7_ZEVE,mod8_ZEVE,mod9_ZEVE,mod10_ZEVE,mod11_ZEVE,mod12_ZEVE,mod13_ZEVE,mod14_ZEVE,mod15_ZEVE,mod16_ZEVE,mod17_ZEVE,mod18_ZEVE,mod19_ZEVE,mod20_ZEVE)
ZEVE_results<-createAicTable(ZEVE_models)
summary(ZEVE_results)
capture.output(ZEVE_results,file="nwhi_ZEVE.txt")

write.table((ZEVE_results[["table"]]),file = "nwhi_ZEVE_AICTable.csv",sep = ",")

ZEVE.psi.ma<-modAvg(aic.tab=ZEVE_results,param="psi",index = 1:nrow(ZEVE_results$table),conf = 0.95,predict = F,global_nwhi)
ZEVE.p.ma<-modAvg(aic.tab=ZEVE_results,param="p",index = 1:nrow(ZEVE_results$table),conf = 0.95,predict = F,global_nwhi)

write.table(ZEVE.psi.ma,file="nwhi_ZEVE_psi.csv",sep=",")
write.table(ZEVE.p.ma,file="nwhi_ZEVE_p.csv",sep=",")

#################################################################################################################################





