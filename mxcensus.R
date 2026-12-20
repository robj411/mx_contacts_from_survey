library(data.table)
library(ggplot2)
library(viridis)
library(mgcv)

## data ############################
mxcensus = setDT(read.csv('data/Censo2020_clasificaciones_CPV_csv/Censo2020_CPV_CB_Personas_ejemplo_csv.CSV'))

# summarise hh size distribution
mxcensus[,hhsize:=.N, by=ID_VIV]
# write.csv(table(unique(mxcensus[,.(ID_VIV, hhsize)])$hhsize), 'hhsizes.csv', row.names = F)

# remove households with ages not defined and dorm accommodation
cendata = copy(subset(mxcensus, !ID_VIV%in%subset(mxcensus,EDAD==999)$ID_VIV & CLASE_VIV!=10))
# define five-year age bands
maxage = ceiling(max(cendata$EDAD)/5)*5
cendata[,agegroup:=as.character(cut(EDAD, c(seq(0,maxage,by=5),max(cendata$EDAD)),include.lowest=T)),by=EDAD]
# summarise age distribution by group
popsizes = cendata[,.(.N,min(EDAD)),by=agegroup]
setorder(popsizes, V2)
saveRDS(popsizes,'store/cenpopsizes.Rds')
setorder(cendata,EDAD)

## household contacts #######################


cendata[,agegroup80:=as.character(cut(EDAD, c(seq(0,80,by=5),max(cendata$EDAD)),include.lowest=T)),by=EDAD]
sdcols = as.character(unique(cendata$agegroup80))
cendata[, c(sdcols) := lapply(sdcols, function(x) sum(agegroup80==x)),by=ID_VIV]
averageperhousehold = unique(cendata[,.(.SD, ID_VIV), .SDcols = sdcols])[,lapply(.SD,mean)]

hhstructure = cendata[, lapply(.SD, mean), by=agegroup80, .SDcols = sdcols]
##!! need to remove diagonal
mattoplot = setDT(reshape2::melt(hhstructure, id.vars='agegroup80', variable.factor = F))

mattoplot[agegroup80==variable, value:=value-1, by=.(agegroup80,variable)]
hhplot <- ggplot(mattoplot) +
  geom_tile(aes(x=factor(agegroup80,levels=sdcols),y=factor(variable,levels=sdcols),fill=(value))) +
  scale_fill_viridis_c() +
  labs(x='Who',y='Whom',fill='People') +
  theme_bw(base_size=16) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(hhplot, filename='figures/hhcensus.png')
setnames(mattoplot,c('agegroup80','variable'),c('Who','Whom'))
saveRDS(mattoplot, file='store/hhcontacts.Rds')

