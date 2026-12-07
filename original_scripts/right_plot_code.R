## =============================================================================
## Original thesis file copied from drive/code/right_plot_code.R
## Purpose : Family-level aggregate plots of MHI counts by sector, species, and island.
## Packages: uses dplyr verbs; no library() at the top of the file
## Paths   : historical paths (for example file.choose() or C:/Users/...) are left as they were.
##           This copy was not rewritten to use THESIS_DIR.
##           This is a portable copy; the original file was not changed.
## =============================================================================
fam_num<-read.csv(file.choose())


mhi_gone<-fam_num%>%group_by(FAMILY)
group_split(mhi_gone)
group_keys(mhi_gone)
split_num<-split(mhi_gone,mhi_gone$FAMILY)

acan_num<-split_num$Acanthuridae
acan_avg<-aggregate(acan_num,by=list(acan_num$NOAA_Sec,acan_num$SPECIES,acan_num$ISLAND),mean)
acan_avg<-acan_avg[-4:-9]


balis_num<-split_num$Balistidae
balis_avg<-aggregate(balis_num,by=list(balis_num$NOAA_Sec,balis_num$SPECIES,balis_num$ISLAND),mean)
balis_avg<-balis_avg[-4:-9]


caran_num<-split_num$Carangidae
  caran_avg<-aggregate(caran_num,by=list(caran_num$NOAA_Sec,caran_num$SPECIES,caran_num$ISLAND),mean)
caran_avg<-caran_avg[-4:-9]


chaet_num<-split_num$Chaetodontidae
  chaet_avg<-aggregate(chaet_num,by=list(chaet_num$NOAA_Sec,chaet_num$SPECIES,chaet_num$ISLAND),mean)
chaet_avg<-chaet_avg[-4:-9]


holo_num<-split_num$Holocentridae
  holo_avg<-aggregate(holo_num,by=list(holo_num$NOAA_Sec,holo_num$SPECIES,holo_num$ISLAND),mean)
holo_avg<-holo_avg[-4:-9]


lab_num<-split_num$Labridae
  lab_avg<-aggregate(lab_num,by=list(lab_num$NOAA_Sec,lab_num$SPECIES,lab_num$ISLAND),mean)
lab_avg<-lab_avg[-4:-9]


leth_num<-split_num$Lethrinidae
  leth_avg<-aggregate(leth_num,by=list(leth_num$NOAA_Sec,leth_num$SPECIES,leth_num$ISLAND),mean)
leth_avg<-leth_avg[-4:-9]


lutj_num<-split_num$Lutjanidae
  lutj_avg<-aggregate(lutj_num,by=list(lutj_num$NOAA_Sec,lutj_num$SPECIES,lutj_num$ISLAND),mean)
lutj_avg<-lutj_avg[-4:-9]


mull_num<-split_num$Mullidae
  mull_avg<-aggregate(mull_num,by=list(mull_num$NOAA_Sec,mull_num$SPECIES,mull_num$ISLAND),mean)
mull_avg<-mull_avg[-4:-9]


poma_num<-split_num$Pomacentridae
  poma_avg<-aggregate(poma_num,by=list(poma_num$NOAA_Sec,poma_num$SPECIES,poma_num$ISLAND),mean)
poma_avg<-poma_avg[-4:-9]


scar_num<-split_num$Scaridae
  scar_avg<-aggregate(scar_num,by=list(scar_num$NOAA_Sec,scar_num$SPECIES,scar_num$ISLAND),mean)
scar_avg<-scar_avg[-4:-9]


serr_num<-split_num$Serranidae
serr_avg<-aggregate(serr_num,by=list(serr_num$NOAA_Sec,serr_num$SPECIES,serr_num$ISLAND),mean)
serr_avg<-serr_avg[-4:-9]


acan_isle_perc<-ggscatter(acan_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
acan_sector_perc<-ggscatter(acan_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
acan_spec_perc<-ggscatter(acan_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

balis_isle_perc<-ggscatter(balis_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
balis_sector_perc<-ggscatter(balis_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
balis_spec_perc<-ggscatter(balis_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

caran_isle_perc<-ggscatter(caran_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
caran_sector_perc<-ggscatter(caran_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
caran_spec_perc<-ggscatter(caran_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

chaet_isle_perc<-ggscatter(chaet_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
chaet_sector_perc<-ggscatter(chaet_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
chaet_spec_perc<-ggscatter(chaet_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

holo_isle_perc<-ggscatter(holo_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
holo_sector_perc<-ggscatter(holo_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
holo_spec_perc<-ggscatter(holo_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

lab_isle_perc<-ggscatter(lab_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
lab_sector_perc<-ggscatter(lab_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
lab_spec_perc<-ggscatter(lab_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

leth_isle_perc<-ggscatter(leth_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
leth_sector_perc<-ggscatter(leth_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
leth_spec_perc<-ggscatter(leth_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

lutj_isle_perc<-ggscatter(lutj_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
lutj_sector_perc<-ggscatter(lutj_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
lutj_spec_perc<-ggscatter(lutj_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

mull_isle_perc<-ggscatter(mull_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
mull_sector_perc<-ggscatter(mull_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
mull_spec_perc<-ggscatter(mull_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

poma_isle_perc<-ggscatter(poma_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
poma_sector_perc<-ggscatter(poma_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
poma_spec_perc<-ggscatter(poma_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

scar_isle_perc<-ggscatter(scar_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
scar_sector_perc<-ggscatter(scar_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
scar_spec_perc<-ggscatter(scar_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)

serr_isle_perc<-ggscatter(serr_avg,"perc_diff","Perc_N_mix",color = "Group.3",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
serr_sector_perc<-ggscatter(serr_avg,"perc_diff","Perc_N_mix",color = "Group.1",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)
serr_spec_perc<-ggscatter(serr_avg,"perc_diff","Perc_N_mix",color = "Group.2",alpha=0.1,mean.point = TRUE)+geom_point(alpha=1/20)+geom_abline(slope = 1,intercept = 0)+ geom_hline(yintercept=0)+geom_vline(xintercept = 0)



ggarrange(acan_spec_perc,balis_spec_perc,caran_spec_perc,chaet_spec_perc,holo_spec_perc,lab_spec_perc,leth_spec_perc,lutj_spec_perc,mull_spec_perc,poma_spec_perc,scar_spec_perc,serr_spec_perc,ncol = 4,nrow = 3,labels = c("Acanthuridae","Balistidae","Carangidae","Chaetodontidae","Holocentridae","Labridae","Lethrinidae","Lutjanidae","Mullidae","Pomacentridae","Scaridae","Serranidae"),common.legend = TRUE,legend = "bottom")
ggarrange(acan_isle_perc,balis_isle_perc,caran_isle_perc,chaet_isle_perc,holo_isle_perc,lab_isle_perc,leth_isle_perc,lutj_isle_perc,mull_isle_perc,poma_isle_perc,scar_isle_perc,serr_isle_perc,ncol = 4,nrow = 3,labels = c("Acanthuridae","Balistidae","Carangidae","Chaetodontidae","Holocentridae","Labridae","Lethrinidae","Lutjanidae","Mullidae","Pomacentridae","Scaridae","Serranidae"),common.legend = TRUE,legend = "bottom")
ggarrange(acan_sector_perc,balis_sector_perc,caran_sector_perc,chaet_sector_perc,holo_sector_perc,lab_sector_perc,leth_sector_perc,lutj_sector_perc,mull_sector_perc,poma_sector_perc,scar_sector_perc,serr_sector_perc,ncol = 4,nrow = 3,labels = c("Acanthuridae","Balistidae","Carangidae","Chaetodontidae","Holocentridae","Labridae","Lethrinidae","Lutjanidae","Mullidae","Pomacentridae","Scaridae","Serranidae"),common.legend = TRUE,legend = "bottom")
warnings()



cor.test(acan_avg$SSB,acan_avg$perc_diff,method = "spearman")
summary(acan_corr)
cor.test(acan_avg$SSB,acan_avg$Perc_N_mix,method = "spearman")

Weights(abab_aic_tab)
Weights(abab_bic_tab)
weights(am)<-abab_aic_tab
