## =============================================================================
## Original thesis file copied from drive/code/size_bin_bi.R
## Purpose : Join MHI biodiversity-index data with the psi/p merge file and clean unused factors.
## Packages: tidyverse
## Paths   : historical paths (for example file.choose() or C:/Users/...) are left as they were.
##           This copy was not rewritten to use THESIS_DIR.
##           This is a portable copy; the original file was not changed.
## =============================================================================
library(tidyverse)

######## install and use tidyverse package #############################################################

mhi_data<-read.csv(file.choose())

########### Load the main data file that has the biodiversity index along with psi and p included #################################

mhi_merge<-read.csv(file.choose())

######################################load the main merge file ##############################################3333333

mhi_data<-mhi_data[,-12]
mhi_data<-mhi_data[,-15]

########### Clear out unused factors in the dataset such as repitition and zone ############################################

mhi_bi<-subset(mhi_data,select = c(SITE,SPECIES,bi))

######### subset data with just species, site, and biomass density index (b'i) ###############################################

# mhi_bi_avg<-mhi_bi%>%group_by(SITE,SPECIES)%>%summarise(bi_avg=mean(mhi_bi$bi))

################## gives the same average for the whole data set but puts all species together by site ########################

mhi_bi_avg<-aggregate(mhi_bi,by=list(SITE=mhi_bi$SITE,SPECIES=mhi_bi$SPECIES),FUN="mean")

mhi_bi_avg<-mhi_bi_avg[,-3]

############################### biomass index is now averaged by site and species ######################################


