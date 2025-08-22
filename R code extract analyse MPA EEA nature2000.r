#####################################################################################
##### MARHAB 23 Feb 2024
####################################################################################

## extract from natura2000 EEA mpa id for which sand bank and bivalve biogenic reefs are features

## make sure to distinguish MPA for which those are primary or additional features
## find management schemes in free text
## detect conservation status trend
## note: we are in 2025; this is based on the last iteration of the dataset, which means for the
## period 2007-2018 published in 2020. we should be able to update (if need be) this code sequence in 2026 with
## the 2019-2024 assessment dataset

## server was down when I got to it so lazy direct download instead.
## permanent url of downloaded files is https://sdi.eea.europa.eu/datashare/s/D7H3P5APkSLL6F7/download

options(stringsAsFactors = FALSE)
library(tidyverse)
library(sf)

THELAYERS<-st_layers("/MARHAB/eea_v_3035_10_mio_art17-2013-2018_p_2013-2018_v01_r00/Art17-2013-2018_GPKG/art17_2013_2018_public.gpkg")

habitatassessment<- st_read("t/MARHAB/eea_v_3035_10_mio_art17-2013-2018_p_2013-2018_v01_r00/Art17-2013-2018_GPKG/art17_2013_2018_public.gpkg",layer=THELAYERS$name[6])

habitatMS<- st_read("/MARHAB/eea_v_3035_10_mio_art17-2013-2018_p_2013-2018_v01_r00/Art17-2013-2018_GPKG/art17_2013_2018_public.gpkg",layer=THELAYERS$name[2])


#######################################
### we retrieve uk via emerald network
# to match date we use the 2024 version (2023 reporting) version 2023, Feb 2024



############################################################
####
#now the natura2000 network data
#permanent URL of gpkg #2021 version 12 (Oct 2022)
#https://sdi.eea.europa.eu/datashare/s/fAL7bpzZGHjiFL4/download

# site.tabular<-list.files("/MARHAB/eea_v_3035_100_k_natura2000_p_2021_v12_r01/TABULAR/CSV/",full.names=T)

#updated


############################################################
####
#now the natura2000 network data
#permanent URL of gpkg #2023 version 1 (Feb 2025)
#https://sdi.eea.europa.eu/datashare/s/fAL7bpzZGHjiFL4/download

site.tabular<-list.files("/MARHAB/eea_t_natura2000_p_2023_v01_r00/CSV files/",full.names=T)



mpa<-read.csv(site.tabular[8],header=T)
habitat<-read.csv(site.tabular[4],header=T)
habitatclass<-read.csv(site.tabular[3],header=T)
designation<-read.csv(site.tabular[2],header=T)
species<-read.csv(site.tabular[10],header=T)
otherspecies<-read.csv(site.tabular[9],header=T)
impact<-read.csv(site.tabular[5],header=T)
management<-read.csv(site.tabular[6],header=T)

str(species)


biogenic.species<-c(
#"Sabellaria alveolata", # worm - honeycomb
#"Sabellaria spinulosa",
"Mytilus edulis", #blue mussel
"Modiolus modiolus", #horse mussel
#"Serpula vermicularis", #polychaete
"Ostrea edulis" #european flat oyster
)


tolower(biogenic.species)%in%tolower(species$SPECIESNAME)
#not in Annex lists

tolower(biogenic.species)%in%tolower(otherspecies$SPECIESNAME)
##in other species

marinehabitatsAnnex<-c(
"Sandbanks which are slightly covered by sea water all the time",
"Posidonia beds",
"Estuaries",
"Mudflats and sandflats not covered by seawater at low tide",
"Large shallow inlets and bays",
"Reefs",
"Submarine structures made by leaking gases",
"Boreal Baltic narrow inlets",
"Submerged or partially submerged sea caves"
)

otherspecies_reef<-otherspecies[which(tolower(otherspecies$SPECIESNAME)%in%tolower(biogenic.species)),]
otherspecies_oyster_reef<-otherspecies[which(tolower(otherspecies$SPECIESNAME)%in%tolower(biogenic.species[3])),]
otherspecies_mussel_reef<-otherspecies[which(tolower(otherspecies$SPECIESNAME)%in%tolower(biogenic.species[1:2])),]

#motivation in other species A: National Red List Data; B: Endemics; C: International Conventions (including Berne, Bonn and Biodiversity); D: Other reasons


mussels<-c("mytilus", "modiolus", "mussel", "musling","midija","mossel","muschel","mejillón","simpukka","moule","dagnja",
			"cozza","mitilo","mīdija","mussla","małż","μύδι","mýdi","mida","мида","mexilhão","školjka","blåskjell","o-skjell")
			
oysters<-c("ostrea","oyster","østers","øster","austrė","oester","auster","ostra","osteri","huître","kamenica","ostrica",
			"austeres","ostron","oester","ostryga","στρείδι","streídi","стрида","strida","ostra","ostriga","auster")

musselquery<-paste0(mussels,collapse="|")
oysterquery<-paste0(oysters,collapse="|")

 mpa$QUALITY


musselspresentquality<-grepl(musselquery,  tolower(mpa$QUALITY), ignore.case = TRUE, perl = TRUE)
oysterspresentquality<-grepl(oysterquery,  tolower(mpa$QUALITY), ignore.case = TRUE, perl = TRUE)

musselspresentother<-grepl(musselquery,  tolower(mpa$OTHERCHARACT), ignore.case = TRUE, perl = TRUE)
oysterspresentother<-grepl(oysterquery,  tolower(mpa$OTHERCHARACT), ignore.case = TRUE, perl = TRUE)

mpacitingspecies_quality<-mpa[unique(c(which(musselspresentquality==TRUE),which(oysterspresentquality==TRUE))),]
mpacitingspecies_others<-mpa[unique(c(which(musselspresentother==TRUE),which(oysterspresentother==TRUE))),]

mpaciting_mussel_quality<-mpa[unique(which(musselspresentquality==TRUE)),]
mpaciting_mussel_others<-mpa[unique(which(musselspresentother==TRUE)),]

mpaciting_oyster_quality<-mpa[unique(which(oysterspresentquality==TRUE)),]
mpaciting_oyster_others<-mpa[unique(which(oysterspresentother==TRUE)),]


#removing freshwater mussels
mpacitingspecies_quality<-mpacitingspecies_quality[!is.na(mpacitingspecies_quality$MARINE_AREA_PERCENTAGE)&(mpacitingspecies_quality$MARINE_AREA_PERCENTAGE>0),]
mpacitingspecies_others<-mpacitingspecies_others[!is.na(mpacitingspecies_others$MARINE_AREA_PERCENTAGE)&(mpacitingspecies_others$MARINE_AREA_PERCENTAGE>0),]

freshwater<-paste0(c("elvemusling","anodonta","margaritifera","unio crassus","målarmussla","river mussel","pearl mussel","freshwater mussel","fossil","marathon","hemidactylus","umida","húmida"),collapse="|")
#we have seafront rivers

mpacitingspecies_quality<-mpacitingspecies_quality[!grepl(freshwater,tolower(mpacitingspecies_quality$QUALITY),ignore.case = TRUE, perl = TRUE),]
mpacitingspecies_others<-mpacitingspecies_others[!grepl(freshwater,tolower(mpacitingspecies_others$QUALITY),ignore.case = TRUE, perl = TRUE),]

mpaciting_mussel_quality<-mpaciting_mussel_quality[!is.na(mpaciting_mussel_quality$MARINE_AREA_PERCENTAGE)&(mpaciting_mussel_quality$MARINE_AREA_PERCENTAGE>0),]
mpaciting_mussel_others<-mpaciting_mussel_others[!is.na(mpaciting_mussel_others$MARINE_AREA_PERCENTAGE)&(mpaciting_mussel_others$MARINE_AREA_PERCENTAGE>0),]

mpaciting_mussel_quality<-mpaciting_mussel_quality[!grepl(freshwater,tolower(mpaciting_mussel_quality$QUALITY),ignore.case = TRUE, perl = TRUE),]
mpaciting_mussel_others<-mpaciting_mussel_others[!grepl(freshwater,tolower(mpaciting_mussel_others$QUALITY),ignore.case = TRUE, perl = TRUE),]

mpaciting_oyster_quality<-mpaciting_oyster_quality[!is.na(mpaciting_oyster_quality$MARINE_AREA_PERCENTAGE)&(mpaciting_oyster_quality$MARINE_AREA_PERCENTAGE>0),]
mpaciting_oyster_others<-mpaciting_oyster_others[!is.na(mpaciting_oyster_others$MARINE_AREA_PERCENTAGE)&(mpaciting_oyster_others$MARINE_AREA_PERCENTAGE>0),]


# marine_mpa<-mpa[!is.na(mpa$MARINE_AREA_PERCENTAGE)&(mpa$MARINE_AREA_PERCENTAGE>0),]
# marinesite<-unique(marine_mpa$SITECODE)
#########################################
#########################################
#########################################
#########################################
##EMERALD


emerald.site.tabular<-list.files("/MARHAB/emerald_TABULAR_coe_t_emerald_p_2022-2023_v01_r00/",full.names=T)


empa<-read.csv(emerald.site.tabular[5],header=T)
ehabitat<-read.csv(emerald.site.tabular[7],header=T)
ehabitatclass<-read.csv(emerald.site.tabular[6],header=T)
edesignation<-read.csv(emerald.site.tabular[4],header=T)
especies<-read.csv(emerald.site.tabular[12],header=T)
eotherspecies<-read.csv(emerald.site.tabular[11],header=T)
eimpact<-read.csv(emerald.site.tabular[8],header=T)
emanagement<-read.csv(emerald.site.tabular[9],header=T)


eotherspecies_reef<-eotherspecies[which(tolower(eotherspecies$SPECIESNAME)%in%tolower(biogenic.species)),]
eotherspecies_reef<-eotherspecies_reef[eotherspecies_reef$COUNTRY_CODE=="UK",]

emusselspresentquality<-grepl(musselquery,  tolower(empa$QUALITY), ignore.case = TRUE, perl = TRUE)
eoysterspresentquality<-grepl(oysterquery,  tolower(empa$QUALITY), ignore.case = TRUE, perl = TRUE)

emusselspresentother<-grepl(musselquery,  tolower(empa$OTHERCHARACT), ignore.case = TRUE, perl = TRUE)
eoysterspresentother<-grepl(oysterquery,  tolower(empa$OTHERCHARACT), ignore.case = TRUE, perl = TRUE)

empacitingspecies_quality<-empa[unique(c(which(emusselspresentquality==TRUE),which(eoysterspresentquality==TRUE))),]
empacitingspecies_others<-empa[unique(c(which(emusselspresentother==TRUE),which(eoysterspresentother==TRUE))),]

empaciting_mussel_quality<-empa[unique(which(emusselspresentquality==TRUE)),]
empaciting_mussel_others<-empa[unique(which(emusselspresentother==TRUE)),]

empaciting_oyster_quality<-empa[unique(which(eoysterspresentquality==TRUE)),]
empaciting_oyster_others<-empa[unique(which(eoysterspresentother==TRUE)),]


#only UK sites
empacitingspecies_quality<-empacitingspecies_quality[empacitingspecies_quality$COUNTRY_CODE=="UK",]
empacitingspecies_others<-empacitingspecies_others[empacitingspecies_others$COUNTRY_CODE=="UK",]

empaciting_mussel_quality<-empaciting_mussel_quality[empaciting_mussel_quality$COUNTRY_CODE=="UK",]
empaciting_mussel_others<-empaciting_mussel_others[empaciting_mussel_others$COUNTRY_CODE=="UK",]

empaciting_oyster_quality<-empaciting_oyster_quality[empaciting_oyster_quality$COUNTRY_CODE=="UK",]
empaciting_oyster_others<-empaciting_oyster_others[empaciting_oyster_others$COUNTRY_CODE=="UK",]


#removing freshwater mussels
empacitingspecies_quality<-empacitingspecies_quality[!is.na(empacitingspecies_quality$MARINE_AREA_PERCENTAGE)&(empacitingspecies_quality$MARINE_AREA_PERCENTAGE>0),]
empacitingspecies_others<-empacitingspecies_others[!is.na(empacitingspecies_others$MARINE_AREA_PERCENTAGE)&(empacitingspecies_others$MARINE_AREA_PERCENTAGE>0),]

empacitingspecies_quality<-empacitingspecies_quality[!grepl(freshwater,tolower(empacitingspecies_quality$QUALITY),ignore.case = TRUE, perl = TRUE),]
empacitingspecies_others<-empacitingspecies_others[!grepl(freshwater,tolower(empacitingspecies_others$QUALITY),ignore.case = TRUE, perl = TRUE),]

empaciting_mussel_quality<-empaciting_mussel_quality[!is.na(empaciting_mussel_quality$MARINE_AREA_PERCENTAGE)&(empaciting_mussel_quality$MARINE_AREA_PERCENTAGE>0),]
empaciting_mussel_others<-empaciting_mussel_others[!is.na(empaciting_mussel_others$MARINE_AREA_PERCENTAGE)&(empaciting_mussel_others$MARINE_AREA_PERCENTAGE>0),]

empaciting_mussel_quality<-empaciting_mussel_quality[!grepl(freshwater,tolower(empaciting_mussel_quality$QUALITY),ignore.case = TRUE, perl = TRUE),]
empaciting_mussel_others<-empaciting_mussel_others[!grepl(freshwater,tolower(empaciting_mussel_others$QUALITY),ignore.case = TRUE, perl = TRUE),]

empaciting_oyster_quality<-empaciting_oyster_quality[!is.na(empaciting_oyster_quality$MARINE_AREA_PERCENTAGE)&(empaciting_oyster_quality$MARINE_AREA_PERCENTAGE>0),]
empaciting_oyster_others<-empaciting_oyster_others[!is.na(empaciting_oyster_others$MARINE_AREA_PERCENTAGE)&(empaciting_oyster_others$MARINE_AREA_PERCENTAGE>0),]

#########################################
#########################################
#########################################

library(ggVennDiagram)
library(ggpubr)

site.otherspecies<-c(otherspecies_reef$SITECODE,eotherspecies_reef$SITECODE)
site.quality<-c(mpacitingspecies_quality$SITECODE,empacitingspecies_quality$SITECODE)
site.characteristics<-c(mpacitingspecies_others$SITECODE,empacitingspecies_others$SITECODE)


site.mussel.otherspecies<-c(otherspecies_mussel_reef$SITECODE,eotherspecies_reef$SITECODE)
site.mussel.quality<-c(mpaciting_mussel_quality$SITECODE,empaciting_mussel_quality$SITECODE)
site.mussel.characteristics<-c(mpaciting_mussel_others$SITECODE,empaciting_mussel_others$SITECODE)


site.oyster.otherspecies<-c(otherspecies_oyster_reef$SITECODE,eotherspecies_reef$SITECODE)
site.oyster.quality<-c(mpaciting_oyster_quality$SITECODE,empaciting_oyster_quality$SITECODE)
site.oyster.characteristics<-c(mpaciting_oyster_others$SITECODE,empaciting_oyster_others$SITECODE)

# List of items
vall <- list(species = site.otherspecies, quality = site.quality, characteristics=site.characteristics)
voyster <- list(species = site.oyster.otherspecies, quality = site.oyster.quality, characteristics=site.oyster.characteristics)
vmussel <- list(species = site.mussel.otherspecies, quality = site.mussel.quality, characteristics=site.mussel.characteristics)

# 2D Venn diagram

allVenn<-ggVennDiagram(vall,label = "count",category.names =c("other species", "habitat quality","other characteristics"))+
theme(legend.position="none")

oysterVenn<-ggVennDiagram(voyster,label = "count",category.names =c("other species", "habitat quality","other characteristics"))+
theme(legend.position="none")

musselVenn<-ggVennDiagram(vmussel,label = "count",category.names =c("other species", "habitat quality","other characteristics"))+
theme(legend.position="none")

png("/MARHAB/venn_speciesdetection.png",width=60,height=20,units="cm",res=200)
ggarrange(allVenn,oysterVenn,musselVenn,ncol=3,nrow=1,labels=c("all species", "oysters", "mussels"))
dev.off()


#388 sites

nrow(mpa[!is.na(mpa$MARINE_AREA_PERCENTAGE)&(mpa$MARINE_AREA_PERCENTAGE>0),])
nrow(empa[empa$COUNTRY_CODE=="UK"&!is.na(empa$MARINE_AREA_PERCENTAGE)&(empa$MARINE_AREA_PERCENTAGE>0),])


#########
library(stringr)
getContext <- function(text, look_for, pre = 3, post=pre) {
  # create vector of words (anything separated by a space)
  t_vec <- unlist(strsplit(text, '\\s'))

  # find position of keyword
  matches <- which(t_vec==look_for)

  # return words before & after if any matches
  if(length(matches) > 0) {
    out <- 
      list(before = ifelse(matches-pre < 1, NA, 
                           sapply(matches, function(m) t_vec[(m - pre):(m - 1)])), 
           after = sapply(matches, function(m) t_vec[(m + 1):(m + post)]))

    return(out)
  } else {
    warning('No matches')
  }
}

##is all mussel/oyster mention about what can consitute biogenic reef?


apply(data.frame(tolower(mpaciting_mussel_quality$QUALITY)),1,function(x) getContext(x,"mussels",pre=5))
#seems all good



save(site.otherspecies,site.quality,site.characteristics,site.mussel.otherspecies,site.mussel.quality,site.mussel.characteristics,
site.oyster.otherspecies,site.oyster.quality,site.oyster.characteristics,file="/MARHAB/bivalvereef_sites.Rdata")



SB.code<-"1110"
SB.site.primary<-unique(habitat$SITECODE[habitat$HABITATCODE==SB.code&habitat$HABITAT_PRIORITY=="*"])
SB.site.2ary<-unique(habitat$SITECODE[habitat$HABITATCODE==SB.code&habitat$HABITAT_PRIORITY!="*"])

#emerald habitat code is changed sand banks is :
uksites<-empa$SITECODE[which(empa$COUNTRY_CODE=="UK")]
ehabitatuk<-ehabitat[ehabitat$SITECODE%in%uksites,]
sandbank1code<-empa$SITECODE[which(empa$SITENAME=="Bassurelle Sandbank")]
sandbank2code<-empa$SITECODE[which(empa$SITENAME=="Dogger Bank")]

SB.emerald.code<-ehabitatuk$HABITATCODE[ehabitatuk$SITECODE==sandbank2code]

table(ehabitatuk$HABITATCODE)

SB.esite.primary<-unique(ehabitatuk$SITECODE[ehabitatuk$HABITATCODE==SB.emerald.code])
#SB.esite.2ary<-unique(ehabitatuk$SITECODE[ehabitatuk$HABITATCODE==SB.emerald.code])
#no habitat priority distinction in Emerald

#let's make a table of all this

all.sites<-data.frame(country=empa$COUNTRY_CODE[empa$SITECODE%in%SB.esite.primary],SITECODE=SB.esite.primary, priority=NA,habitat=SB.emerald.code,database="Emerald")


temp<-data.frame(country=mpa$COUNTRY_CODE[mpa$SITECODE%in%SB.site.2ary],SITECODE=SB.site.2ary, priority="no",habitat=SB.code,database="Natura2000")
all.sites<-rbind(all.sites,temp)

temp<-data.frame(country=mpa$COUNTRY_CODE[mpa$SITECODE%in%otherspecies_mussel_reef$SITECODE],SITECODE=otherspecies_mussel_reef$SITECODE, priority="other species",habitat="mussels",database="Natura2000")
all.sites<-rbind(all.sites,temp)

temp<-data.frame(country=mpa$COUNTRY_CODE[mpa$SITECODE%in%otherspecies_oyster_reef$SITECODE],SITECODE=otherspecies_oyster_reef$SITECODE, priority="other species",habitat="oysters",database="Natura2000")
all.sites<-rbind(all.sites,temp)

temp<-data.frame(country=mpa$COUNTRY_CODE[mpa$SITECODE%in%mpaciting_mussel_quality$SITECODE],SITECODE=mpaciting_mussel_quality$SITECODE, priority="quality",habitat="mussels",database="Natura2000")
all.sites<-rbind(all.sites,temp)

temp<-data.frame(country=empa$COUNTRY_CODE[empa$SITECODE%in%empaciting_mussel_quality$SITECODE],SITECODE=empaciting_mussel_quality$SITECODE, priority="quality",habitat="mussels",database="Emerald")
all.sites<-rbind(all.sites,temp)

temp<-data.frame(country=mpa$COUNTRY_CODE[mpa$SITECODE%in%mpaciting_mussel_others$SITECODE],SITECODE=mpaciting_mussel_others$SITECODE, priority="other characteristics",habitat="mussels",database="Natura2000")
all.sites<-rbind(all.sites,temp)

temp<-data.frame(country=empa$COUNTRY_CODE[empa$SITECODE%in%empaciting_mussel_others$SITECODE],SITECODE=empaciting_mussel_others$SITECODE, priority="other characteristics",habitat="mussels",database="Emerald")
all.sites<-rbind(all.sites,temp)

temp<-data.frame(country=mpa$COUNTRY_CODE[mpa$SITECODE%in%mpaciting_oyster_quality$SITECODE],SITECODE=mpaciting_oyster_quality$SITECODE, priority="quality",habitat="oysters",database="Natura2000")
all.sites<-rbind(all.sites,temp)

temp<-data.frame(country=empa$COUNTRY_CODE[empa$SITECODE%in%empaciting_oyster_quality$SITECODE],SITECODE=empaciting_oyster_quality$SITECODE, priority="quality",habitat="oysters",database="Emerald")
all.sites<-rbind(all.sites,temp)


temp<-data.frame(country=mpa$COUNTRY_CODE[mpa$SITECODE%in%mpaciting_oyster_others$SITECODE],SITECODE=mpaciting_oyster_others$SITECODE, priority="other characteristics",habitat="oysters",database="Natura2000")
all.sites<-rbind(all.sites,temp)



write.csv(all.sites,,file="/MARHAB/retained_designatedsites.csv")

# reef.sites.primary<-unique(habitat$SITECODE[habitat$HABITATCODE==reef.code&habitat$HABITAT_PRIORITY=="*"])
# reef.sites.primary<-unique(habitat$SITECODE[habitat$HABITATCODE==reef.code&habitat$PRIORITY_FORM_HABITAT_TYPE=="Yes"])

table(habitat$CONSERVATION[habitat$HABITATCODE==SB.code])

#A: excellent conservation, B: good conservation, C: average or reduced conservation

###########################
## read the spatial data
library(sf)

THELAYERS<-st_layers("/MARHAB/eea_v_3035_100_k_natura2000_p_2023_v01_r00/Geo package/Natura2000_end2023.gpkg")

eTHELAYERS<-st_layers("/MARHAB/EMERALD_coe_v_3035_100_k_emerald_p_2022-2023_v01_r00/GPKG/Emerald_2023_epsg3035.gpkg") #that's natura2000 epsg

natura2000<- st_read("/MARHAB/eea_v_3035_100_k_natura2000_p_2023_v01_r00/Geo package/Natura2000_end2023.gpkg",layer=THELAYERS$name[1])
emerald<- st_read("/MARHAB/EMERALD_coe_v_3035_100_k_emerald_p_2022-2023_v01_r00/GPKG/Emerald_2023_epsg3035.gpkg",layer=eTHELAYERS$name[1])

emeraldUK<-emerald[emerald$MS=="UK",]


library(dplyr)
all.sites.sf<-bind_rows(natura2000,emeraldUK)

plot(natura2000[natura2000$SITECODE%in%SB.sites,]["SITETYPE"])


library(rnaturalearth)
library(rnaturalearthdata)
world <- ne_countries(returnclass = "sf", scale = "large")
worldw<-st_transform(world,3035)
localsf<-st_crop(worldw, st_bbox(all.sites.sf))

sandbanks<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=all.sites.sf[all.sites.sf$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="A5"|all.sites$habitat=="1110"],],aes(fill = SITETYPE))

mussels<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=all.sites.sf[all.sites.sf$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="mussels"],],aes(fill = SITETYPE))

oysters<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=all.sites.sf[all.sites.sf$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="oysters"],],aes(fill = SITETYPE))




png("/MARHAB/sandbank_mpas.png",width=24,height=20,units="cm",res=400)
sandbanks
dev.off()


png("/MARHAB/mussels_mpas.png",width=24,height=20,units="cm",res=400)
mussels
dev.off()


png("/MARHAB/oysters_mpas.png",width=24,height=20,units="cm",res=400)
oysters
dev.off()

reefs<-"1170"
otherpossiblereefs<-c("1160","1140","1130")

mussel.habitat<-table(habitat$SITECODE[habitat$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="mussels"]],habitat$HABITATCODE[habitat$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="mussels"]])

oyster.habitat<-table(habitat$SITECODE[habitat$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="oysters"]],habitat$HABITATCODE[habitat$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="oysters"]])

emussel.habitat<-table(ehabitat$SITECODE[ehabitat$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="mussels"]],ehabitat$HABITATCODE[ehabitat$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="mussels"]])

eoyster.habitat<-table(ehabitat$SITECODE[ehabitat$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="oysters"]],ehabitat$HABITATCODE[ehabitat$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="oysters"]])

######################
####eoyster.habitat what's going on here ehabitat missing lots of UK codes all the UK9x
#######################

 sum(mussel.habitat[,"1170"]==0)
  sum(emussel.habitat[,"1170"]==0)

#16
#5
sum(mussel.habitat[,"1170"]==1)
sum(emussel.habitat[,"1170"]==1)
#83
#37

mreef<-unique(c(names(which(mussel.habitat[,"1170"]==1)),names(which(oyster.habitat[,"1170"]==1))))

r1140<-unique(c(names(which(mussel.habitat[,"1170"]==0&mussel.habitat[,"1140"]==1)),names(which(oyster.habitat[,"1170"]==0&oyster.habitat[,"1140"]==1))))

 sum(oyster.habitat[,"1170"]==0)
#57
sum(oyster.habitat[,"1170"]==1)
#138

rowSums(mussel.habitat[,c"1170","1160","1140","1130")])

mussel.habitat[,c("1170","1140")]

leftover<-data.frame(SITECODE=row.names(mussel.habitat[which(mussel.habitat[,"1170"]==0&mussel.habitat[,"1140"]==0),]),HABITATCODE=NA)

leftover$HABITATCODE[2]<-"1150"
leftover$HABITATCODE[3]<-"1160"
leftover$HABITATCODE[6]<-"1150"
leftover$HABITATCODE[8]<-"1110"

mpa$QUALITY[mpa$SITECODE%in%leftover$SITECODE[is.na(leftover$HABITATCODE)]]


all.sites$HABITATCODE<-"1110" #sand banks
all.sites$HABITATCODE[all.sites$database=="Emerald"]<-"A5" #sand banks

all.sites$HABITATCODE[all.sites$SITECODE%in%mreef]<-"1170"
all.sites$HABITATCODE[all.sites$SITECODE%in%r1140]<-"1140"


write.csv(all.sites,file="/MARHAB/retained_designatedsites.csv")

all.sites$coverage<-NA
all.sites$pcoverage<-NA


for (i in 1:nrow(all.sites)) {
mpa.area.ha<-as.numeric(st_area(all.sites.sf[all.sites.sf$SITECODE==all.sites$SITECODE[i],])/10000)


if (all.sites$database[i]=="Emerald") {
if (all.sites$HABITATCODE[i]%in%ehabitat$HABITATCODE[ehabitat$SITECODE==all.sites$SITECODE[i]]) {
all.sites$coverage[i]<-ehabitat$COVER_HA[ehabitat$SITECODE==all.sites$SITECODE[i]&ehabitat$HABITATCODE==all.sites$HABITATCODE[i]]
all.sites$pcoverage[i]<-all.sites$coverage[i]/mpa.area.ha
}
} else {

if (all.sites$HABITATCODE[i]%in%habitat$HABITATCODE[habitat$SITECODE==all.sites$SITECODE[i]]) {
all.sites$coverage[i]<-habitat$COVER_HA[habitat$SITECODE==all.sites$SITECODE[i]&habitat$HABITATCODE==all.sites$HABITATCODE[i]]
all.sites$pcoverage[i]<-all.sites$coverage[i]/mpa.area.ha

}

}
}
all.sites$finalhabitat<-all.sites$habitat
all.sites$finalhabitat[all.sites$habitat=="A5"|all.sites$habitat=="1110"]<-"sand banks"


write.csv(all.sites,file="/MARHAB/retained_designatedsites.csv")

coverageplot<-ggplot(all.sites,aes(x=log10(coverage),fill=finalhabitat))+
geom_density(alpha=.4)+theme_minimal()+
xlab("habitat available in designated sites (in hectares- log10)")+
labs(fill="habitat type")

pcoverageplot<-ggplot(all.sites,aes(x=pcoverage,fill=finalhabitat))+
geom_density(alpha=.4)+theme_minimal()+
xlab("proportion of designated sites covered by the habitat")+
labs(fill="habitat type")

library(ggpubr)

png("/MARHAB/coverage density distribution.png",width=24,height=10,units="cm",res=200)

ggarrange(coverageplot,pcoverageplot,labels=c("A","B"),common.legend=TRUE, legend="right")
dev.off()


all.sites$CONSERVATION<-NA

for (i in 1:nrow(all.sites)) {

if (all.sites$database[i]=="Emerald") {
if (all.sites$HABITATCODE[i]%in%ehabitat$HABITATCODE[ehabitat$SITECODE==all.sites$SITECODE[i]]) {
all.sites$CONSERVATION[i]<-ehabitat$CONSERVATION[ehabitat$SITECODE==all.sites$SITECODE[i]&ehabitat$HABITATCODE==all.sites$HABITATCODE[i]]
}
} else {

if (all.sites$HABITATCODE[i]%in%habitat$HABITATCODE[habitat$SITECODE==all.sites$SITECODE[i]]) {
all.sites$CONSERVATION[i]<-habitat$CONSERVATION[habitat$SITECODE==all.sites$SITECODE[i]&habitat$HABITATCODE==all.sites$HABITATCODE[i]]

}

}
}

table(all.sites$finalhabitat,all.sites$CONSERVATION)

consplot<-ggplot(all.sites,aes(x=finalhabitat,fill=CONSERVATION))+
geom_histogram(stat="count")+
theme_minimal()+
xlab("habitat available in designated sites (in hectares- log10)")+
labs(fill="habitat type")


#A: excellent conservation, B: good conservation, C: average or reduced conservation


allsandbanks.sf<-all.sites.sf[match(all.sites$SITECODE[all.sites$finalhabitat=="sand banks"],all.sites.sf$SITECODE),]
allsandbanks.sf<-merge(allsandbanks.sf,all.sites[all.sites$finalhabitat=="sand banks",],by="SITECODE",all.y=FALSE)
allsandbanks.sf$CONSERVATION[allsandbanks.sf$CONSERVATION!="A"&allsandbanks.sf$CONSERVATION!="B"&allsandbanks.sf$CONSERVATION!="C"]<-NA


allmussels.sf<-all.sites.sf[match(all.sites$SITECODE[all.sites$finalhabitat=="mussels"],all.sites.sf$SITECODE),]
allmussels.sf<-merge(allmussels.sf,all.sites[all.sites$finalhabitat=="mussels",],by="SITECODE",all.y=FALSE)
allmussels.sf$CONSERVATION[allmussels.sf$CONSERVATION!="A"&allmussels.sf$CONSERVATION!="B"&allmussels.sf$CONSERVATION!="C"]<-NA


alloysters.sf<-all.sites.sf[match(all.sites$SITECODE[all.sites$finalhabitat=="oysters"],all.sites.sf$SITECODE),]
alloysters.sf<-merge(alloysters.sf,all.sites[all.sites$finalhabitat=="oysters",],by="SITECODE",all.y=FALSE)
alloysters.sf$CONSERVATION[alloysters.sf$CONSERVATION!="A"&alloysters.sf$CONSERVATION!="B"&alloysters.sf$CONSERVATION!="C"]<-NA

table(all.sites$CONSERVATION[all.sites$finalhabitat=="oysters"])


plot(allsandbanks.sf["CONSERVATION"])

cons.summary<-data.frame(habitat=rep(c("sand banks","mussels","oysters"),each=4),conservation=rep(c("A","B","C",NA),3),count=NA,prop=NA)

cons.summary$count<-
c(as.numeric(table(allsandbanks.sf$CONSERVATION)),
sum(is.na(allsandbanks.sf$CONSERVATION)),
as.numeric(table(allmussels.sf$CONSERVATION)),
sum(is.na(allmussels.sf$CONSERVATION)),
as.numeric(table(alloysters.sf$CONSERVATION)),
sum(is.na(alloysters.sf$CONSERVATION)))

cons.summary$prop<-
c(as.numeric(table(allsandbanks.sf$CONSERVATION))/nrow(allsandbanks.sf),
sum(is.na(allsandbanks.sf$CONSERVATION))/nrow(allsandbanks.sf),
as.numeric(table(allmussels.sf$CONSERVATION))/nrow(allmussels.sf),
sum(is.na(allmussels.sf$CONSERVATION))/nrow(allmussels.sf),
as.numeric(table(alloysters.sf$CONSERVATION))/nrow(alloysters.sf),
sum(is.na(alloysters.sf$CONSERVATION))/nrow(alloysters.sf))


barpt<-ggplot(cons.summary,aes(x=habitat,y=prop,fill=conservation))+
geom_bar(stat="identity")+
ylab("proportion of sites")+
theme_minimal()

sbcon<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=allsandbanks.sf,aes(fill = CONSERVATION))

mcon<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=allmussels.sf,aes(fill = CONSERVATION))

ocon<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=alloysters.sf,aes(fill = CONSERVATION))


png("/MARHAB/site_conservation.png",width=28,height=26,units="cm",res=400)
ggarrange(sbcon,mcon,ocon,barpt,labels=c("sand banks","mussels","oysters","summary"),nrow=2,ncol=2,legend="bottom",common.legend=TRUE)
dev.off()



######################################
##impact

impact.mussel<-impact[impact$SITECODE%in%all.sites$SITECODE[all.sites$habitat=="mussels"],]
table(impact.mussel$DESCRIPTION)


### this is an odd variable, not clear what it tells us. let's move to the assessment

####################################################
## latest first: 2013-2018
THELAYERS<-st_layers("/MARHAB/eea_v_3035_10_mio_art17-2013-2018_p_2013-2018_v01_r00/Art17-2013-2018_GPKG/art17_2013_2018_public.gpkg")
assessment18<- st_read("/MARHAB/eea_v_3035_10_mio_art17-2013-2018_p_2013-2018_v01_r00/Art17-2013-2018_GPKG/art17_2013_2018_public.gpkg",layer=THELAYERS$name[2])
table18<- st_read("/MARHAB/eea_v_3035_10_mio_art17-2013-2018_p_2013-2018_v01_r00/Art17-2013-2018_GPKG/art17_2013_2018_public.gpkg",layer=THELAYERS$name[6])


sandbanks18<-assessment18[assessment18$habitatcode=="1110",]
reefs18<-assessment18[assessment18$habitatcode=="1170",]

sb2018area<-sum(st_area(sandbanks18)/1000000)

THELAYERS<-st_layers("/MARHAB/eea_v_3035_10_mio_art17-2007-2012_p_2007-2012_v01_r01/Art17-2007-2012_GPKG/ART17_2007_2012_public.gpkg")
assessment15<- st_read("/MARHAB/eea_v_3035_10_mio_art17-2007-2012_p_2007-2012_v01_r01/Art17-2007-2012_GPKG/ART17_2007_2012_public.gpkg",layer=THELAYERS$name[8])
table15<- st_read("/MARHAB/eea_v_3035_10_mio_art17-2007-2012_p_2007-2012_v01_r01/Art17-2007-2012_GPKG/ART17_2007_2012_public.gpkg",layer=THELAYERS$name[6])

sandbanks15<-assessment15[assessment15$habitatcode=="1110",]
reefs15<-assessment18[assessment15$habitatcode=="1170",]

sb2015area<-sum(as.numeric(st_area(sandbanks15))/1000000)
sum(sandbanks15$area_km2)

assessment09<-st_read("/MARHAB/eea_v_3035_10_mio_cons-status-habitats_p_2001-2006_v01_r00/Art17_Habitats_Distribution.shp")

sandbanks09<-assessment09[assessment09$ASSESMENT=="1110",]
reefs09<-assessment09[assessment09$ASSESMENT=="1170",]

sb2009area<-sum(as.numeric(st_area(sandbanks09))/1000000)

sb2018<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=sandbanks18,aes(fill = region))

sb2015<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=sandbanks15,aes(fill = region))

sb2009<-ggplot()+
geom_sf(data=localsf,colour="gray")+
geom_sf(data=sandbanks09,aes(fill = REGION))

png("/MARHAB/sandbanks2001_2018.png",width=40,height=13,units="cm",res=400)
ggarrange(sb2018,sb2015,sb2009,nrow=1,ncol=3,labels=c("2013-2018","2008-2012","2001-2007"),common.legend=TRUE,legend="bottom")
dev.off()
