{
setwd('~/projects/travel_survey/')
source('common_vars_and_functions.R')

# https://en.www.inegi.org.mx/programas/eod/2017/#microdata

## demography #################################

demdata = setDT(read.dbf('data/bd_eod_2017_dbf/TSDEM.DBF'))
demdata[,age:=factonum(EDAD),by=EDAD]
ptoexclude = subset(demdata,age==99)$ID_SOC
# demdata = subset(demdata,age<99)

agecuts = c(seq(0,95,by=5),97)
demdata[,agegroup:=cut(age, agecuts, include.lowest=T)]
agelabels = levels(demdata$agegroup)

## travel #########################################

data = setDT(read.dbf('data/bd_eod_2017_dbf/TVIAJE.DBF'))

## people to exclude due to missing time info or age
pdtoexclude = c(unique(subset(data, P5_9_1==99|P5_10_1==99)$ID_SOC), ptoexclude)

# exclude under 6s in households with excluded adults
households_to_exclude = subset(demdata, ID_SOC%in%pdtoexclude)$ID_HOG

excluded_children = subset(demdata, ID_HOG%in%households_to_exclude&age<6)$ID_SOC
pdtoexclude = c(excluded_children, pdtoexclude)

## demography with exclusion #########################

# do weights and exclusion

excluded = subset(demdata, ID_SOC%in%pdtoexclude)
included = subset(demdata, !ID_SOC%in%pdtoexclude)
exsum = excluded[,sum(FACTOR),by=agegroup]
insum = included[,sum(FACTOR),by=agegroup]
demdata[,origsum:=sum(FACTOR),by=agegroup]
demdata[!ID_SOC%in%pdtoexclude,newsum:=sum(FACTOR),by=agegroup]
demdata[,newfactor:=FACTOR*(origsum/newsum)]
# max percent weight excluded by age group
max(insum[exsum, on=.(agegroup)][,i.V1/V1]*100)

trimdem = subset(demdata,!ID_SOC%in%pdtoexclude)
factornorm = mean(trimdem$newfactor)
trimdem[,weight:=newfactor/factornorm]
popsizes = trimdem[!ID_SOC%in%pdtoexclude,.N,by=agegroup]
popweights = trimdem[!ID_SOC%in%pdtoexclude,sum(weight),by=agegroup]


## process travel data ###############################
data[trimdem,on=.(ID_SOC),'weight':=i.weight]
trimdata = subset(data,!ID_SOC%in%pdtoexclude)

## impute trips #####################################

locations = c(`01`='Home',
              `02`='School',
              `03`='Office',
              `04`='Factory or workshop',
              `05`='Commercial establishment, market, store, or shopping center',
              `06`='Cultural center or recreational area',
              `07`='Another residence',
              `08`='Hospital, clinic, doctor’s office, or clinical laboratory',
              `09`='Restaurant, bar, or café',
              `10`='Sports facility or gym',
              `11`='Public transport hub or station',
              `12`='Construction site',
              `13`='Other services',
              `14`='Religious site',
              `15`='Public street/space',
              `16`='Other',
              `99`='Don’t know')

purposes = c(`01`='Going home',
             `02`='Going to work',
             `03`='Going to study',
             `04`='Shopping (goods or services)',
             `05`='Socializing (with friends or family), sports, or recreation',
             `06`='Dropping off or picking up someone',
             `07`='Running an errand or handling administrative business',
             `08`='Going to the doctor or receiving healthcare',
             `09`='Attending a religious event',
             `10`='Other',
             `99`='Don’t know',
             `b`='Blank')

trimdata[,origin:=locations[P5_6], by=P5_6]
trimdata[,destination:=locations[P5_11A], by=P5_11A]
trimdata[,purpose:=purposes[P5_13], by=P5_13]
trimdata[,age:=factonum(EDAD),by=EDAD]

trimdata[, tripstarttime := clock_minutes(P5_9_1, P5_9_2)]
trimdata[, tripendtime   := clock_minutes(P5_10_1, P5_10_2)]

# school weights from https://en.www.inegi.org.mx/app/cuadroentidad/cdmx/2018/06/6_8
schooldata = setDT(readODS::read_ods('data/schools.ods', sheet = 2))
for(i in 1:nrow(schooldata))
  cat(paste0(schooldata$Level[i],' & ',schooldata$Staff[i],' & ',schooldata$Schools[i],' & ',schooldata$Classrooms[i],' \\\\\n '))

## read in school enrolment data ###################################
enrolment = read.csv('data/school_enrolment_age.csv', fileEncoding='latin1')
enrolment$DATA = as.numeric(enrolment$DATA)
cdmx = subset(enrolment, Entidad.federativa=='Ciudad de México'&Sexo=='Total'&Grupos.de.edad=='03-05 años'&Condición.de.asistencia.escolar%in%c('No asiste a la escuela','Asiste a la escuela'))
fractionschool = subset(cdmx, Condición.de.asistencia.escolar=='Asiste a la escuela')$DATA/sum(cdmx$DATA)

## assign all school trips to a type of school ###################################
set.seed(3)
trimdem[,minage:=min(age),by=ID_HOG]
trimdata[trimdem,on='ID_SOC','minage':=i.minage]

# using the following translations and age groups:
# Preescolar	3–5	Preschool
# Primaria	6–11	Primary
# Secundaria	12–14	Lower secondary
# Bachillerato general	15–17	General upper secondary
# Bachillerato tecnológico y niveles equivalentes	15–17	Technical upper secondary and equivalent programmes
schooltypes = c('Preschool','Primary','Secondary','Upper secondary','University')
saveRDS(schooltypes,'store/schooltypes.Rds')
schoolallocs = rep(schooltypes,c(6,6,3,3,100))
staffalloc = schooldata$Staff[-1]/sum(schooldata$Staff[-1])
# two types of upper secondary
staffalloc[4] = sum(staffalloc[4:5])
##!! need something for university, or leave it as 0, as workers in universities probably don't call them 'schools'
uniweight = with(trimdata[destination%in%c(schoolallocs)&purpose=='Going to study'&P5_3==1,],sum(destination=='University')/length(destination))
staffalloc[5] = 0
cdmx = subset(enrolment, Entidad.federativa=='Ciudad de México'&Sexo=='Total'&Grupos.de.edad!='Total'&Condición.de.asistencia.escolar%in%c('Población de 3 años y más','Asiste a la escuela'))

# a person who goes to study goes to their own age-allocated school
trimdata[destination=='School'&purpose=='Going to study',destination:=schoolallocs[age+1],by=age]
# a person who is working is allocated proportional to school staff (omitting university)
trimdata[destination=='School'&purpose%in%c('Going to work','Running an errand or handling administrative business'),destination:=sample(unique(schoolallocs),prob = staffalloc,size=1),by=ID_SOC]
# a person who is taking someone else goes to the school of the youngest person in the household
# all other activities also go with the youngest member of the household. (might be useful to identify university-aged students who live with both parents and younger siblings.)
trimdata[destination=='School',destination:=schoolallocs[minage+1],by=minage] # &purpose=='Dropping off or picking up someone'



source('infant_travel.R')

#################################################################

originns = trimdata[,.N, by = origin]
destinationns = trimdata[,.N, by = destination]
for(i in 1:length(locations)){
  cat(locations[i])
  cat(' & ')
  cat(subset(originns,origin==locations[i])$N)
  cat(' & ')
  cat(subset(destinationns,destination==locations[i])$N)
  cat(' \\\\\n ')
}
purns = trimdata[,.N, by = purpose]
for(i in 1:length(purposes)){
  cat(purposes[i])
  cat(' & ')
  cat(subset(purns,purpose==purposes[i])$N)
  cat(' \\\\\n ')
}

with(trimdata, table(origin, destination))
with(trimdata, table(purpose, destination))
trimdata[,agegroup:=cut(age, agecuts,labels=agelabels, include.lowest=T)]
# trimdata[,agegroup5:=cut(age, agecuts5, include.lowest=T)]

subdata = subset(trimdata,!destination%in%c('Don’t know')&!purpose%in%c('Don’t know')&!origin%in%c('Don’t know'))

ggplot(reshape2::melt(with(subset(subdata,purpose!='Going home'), table(purpose, destination)))) + 
  geom_tile(aes(x=purpose,y=destination,fill=log(value))) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(reshape2::melt(with(subdata, table(origin, destination)))) + 
  geom_tile(aes(x=origin,y=destination,fill=log(value))) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

##########################################################
trimdata[,tripspp:=.N,by=ID_SOC]
trimdata[,tripsppperday:=.N,by=.(P5_3,ID_SOC)]
subset(trimdata,tripsppperday>3)

trimdata[,nidvia:=.N,by=ID_VIA]

# trimdata[, tripstarttime:=as.numeric(seconds(tohour(P5_9_1) + tominute(P5_9_2)))/60/60]
# trimdata[, tripendtime:=as.numeric(seconds(tohour(P5_10_1) + tominute(P5_10_2)))/60/60]

## identify starts and ends of days
setorder(trimdata, ID_SOC, P5_3, N_VIA)
trimdata[,rowid:=1:nrow(trimdata)]
trimdata[, starttime := tripendtime]
trimdata[, endtime := shift(tripstarttime, type = "lead", fill = 1440), by = .(ID_SOC, P5_3)]
trimdata[,tripnumber:=1:length(N_VIA),by=.(ID_SOC,P5_3)]
trimdata[,daystrips:=max(tripnumber),by=.(ID_SOC,P5_3)]
trimdata[,startday:=tripnumber==1,by=tripnumber]
trimdata[,endday:=tripnumber==daystrips,by=.(tripnumber, daystrips)]

paste0(nrow(subset(trimdata,endday==T)),' trips are the last trip of the day')
paste0('Of those, ', nrow(subset(trimdata,endday==T&destination!='Home')),' are not to the home')
paste0(nrow(subset(trimdata,startday==T&origin!='Home')),' of the first trips of the day do not start in the home')
paste0(nrow(subset(trimdata,startday==T&origin!='Home'&destination=='Home')),' of those are to the home')

trimdata[endtime<starttime, endtime:=endtime+1440]
trimdata[, duration:=endtime-starttime]
ggplot(trimdata) +
  geom_histogram(aes(x=duration/60,fill=factor(P5_3,labels=c('Weekday','Saturday'))),position='dodge') +
  facet_wrap(~destination, scales='free') +
  theme_bw() +
  theme(legend.position = 'top') +
  labs(x='Duration (hours)',y='Number of people',fill='')
}

## commerce #################################
commerce = subset(trimdata,destination=='Commercial establishment, market, store, or shopping center')
commerce[, timepoints := Map(function(start, end) seq(start, end, by = 1),starttime, endtime)]
overlapdensity = commerce[,table(unlist(timepoints))]
plot(overlapdensity)

meltcommerce = commerce[,unlist(timepoints),by=rowid]
setnames(meltcommerce,'V1','tp')
# meltcommerce[commerce[,.(rowid,agegroup,weight)],on='rowid',c('agegroup','weight'):=.(i.agegroup,i.weight)]
meltcommerce <- data.table(
  agegroup = rep(commerce$agegroup, times = lengths(commerce$timepoints)),
  weight = rep(commerce$weight, times = lengths(commerce$timepoints)),
  tp = unlist(commerce$timepoints, use.names = FALSE)
)
commercebyage = meltcommerce[,sum(weight),by=.(tp,agegroup)]
profiles = dcast(commercebyage,formula=tp~agegroup,value.var='V1',fill=0)
sdcols = colnames(profiles)[-1]
sapply(sdcols, function(x) sapply(sdcols, function(y)
  sum(profiles[[x]]/60/24*profiles[[y]]/subset(popweights, agegroup==y)$V1)
))

## Office #################################
Office = subset(trimdata,destination=='Office')
Office[, timepoints := Map(function(start, end) seq(start, end, by = 1),starttime, endtime)]
overlapdensity = Office[,table(unlist(timepoints))]
plot(overlapdensity)

Officebyage <- data.table(
  agegroup = rep(Office$agegroup, times = lengths(Office$timepoints)),
  time = unlist(Office$timepoints, use.names = FALSE)
)
profiles = dcast(Officebyage[,.N,by=.(time,agegroup)],formula=time~agegroup,value.var='N',fill=0)
sdcols = colnames(profiles)[-1]
sapply(sdcols, function(x) sapply(sdcols, function(y)
  sum(profiles[[x]]*profiles[[y]])/60/24/subset(popsizes, agegroup==y)$N
))

ggplot(Officebyage) +
  geom_histogram(aes(x=time/60,fill=agegroup),alpha=.3,position='identity')
ggplot(Office[!purpose%in%'Other',unlist(timepoints),by=purpose]) +
  geom_histogram(aes(x=V1/60,fill=purpose),alpha=.3,position='identity')


## all #################################
destmap = c(`Transport hub`="Public transport hub or station",                     
            Home="Home",                           
            Preschool="Preschool",                                                     
            Primary="Primary",                                                     
            Secondary="Secondary",                                                     
            `Upper secondary`="Upper secondary",                                                     
            University="University",                                                     
            # School="School",                                                     
            Commerce="Commercial establishment, market, store, or shopping center",
            Office="Office",
            `Another residence`="Another residence",
            Cultural="Cultural center or recreational area",       
            Factory="Factory or workshop",                      
            Other="Other",                                       
            `Sport facility`="Sports facility or gym",          
            `Public space`="Public street/space",                                    
            Medical="Hospital, clinic, doctor’s office, or clinical laboratory",  
            Restaurant="Restaurant, bar, or café", 
            `Religious site`="Religious site",                                  
            `Construction site`="Construction site",                                          
            `Other services`="Other services",                                         
            Other="Don’t know" )


trimdata[,newdest:=names(destmap)[which(destmap==destination)],by=destination]

dayids = unique(trimdata$P5_3)
dayweights = c(5,2)/7

get_overlap = function(locale){
  daymats = list()
  # locale[, timepoints:=list(list(round(seq(starttime,endtime,by=1/60),3))),by=rowid]
  locale[, timepoints:=Map(function(start, end) seq(start, end, by = 1),starttime, endtime)]
  for(dayid in dayids){
    meltlocale = locale[P5_3==dayid, unlist(timepoints),by=rowid]
    setnames(meltlocale,'V1','tp')
    meltlocale[locale[,.(rowid,agegroup,weight)],on='rowid',c('agegroup','weight'):=.(i.agegroup,i.weight)]
    localebyage = meltlocale[,sum(weight),by=.(tp,agegroup)]
    profiles = dcast(localebyage,formula=tp~agegroup,value.var='V1',fill=0)
    sdcols = colnames(profiles)[-1]
    # print(sum(profiles[[sdcols[2]]]/60/24)/subset(popweights, agegroup==sdcols[2])$V1)
    daymats[[dayid]] = reshape2::melt(sapply(sdcols, function(v) sapply(sdcols, function(y)
      dayweights[as.numeric(dayid)] * sum( (profiles[[v]]/60/24)*
            (profiles[[y]]/subset(popweights, agegroup==y)$V1))
    )))
    daymats[[dayid]]$day = c('Weekday','Weekend day')[as.numeric(dayid)]
  }
  summat = setDT(do.call(rbind,daymats))
  totaloverlap = summat[,sum(value),by=.(Var1,Var2)]
  list(totaloverlap, summat)
}

# from https://www.inegi.org.mx/app/mapa/denue/default.aspx
# https://en.www.inegi.org.mx/contenidos/app/denue/doc/que_es_el_denue.pdf
buildingdata = readODS::read_ods('data/buildings.ods')
schoolbuildings = subset(buildingdata, grepl('\\(61\\)',ACTIVIDAD))$TOTAL
meanval = schooldata[!Level%in%c('Total'), sum(Classrooms*Schools)/sum(Schools)]
schoolrooms = round(schooldata[!Level%in%c('Total'), Classrooms])

n_venues = c(`Sport facility`	=	subset(buildingdata, grepl('\\(71394\\)',ACTIVIDAD))$TOTAL,
             `Religious site`	=	subset(buildingdata, grepl('\\(81321\\)',ACTIVIDAD))$TOTAL,
             Cultural	=	sum(subset(buildingdata, grepl('\\(71[1-2]\\)',ACTIVIDAD))$TOTAL),
             Restaurant	=	subset(buildingdata, grepl('\\(72251\\)',ACTIVIDAD))$TOTAL,
             Preschool	=	schoolrooms[1],
             Primary	=	schoolrooms[2],
             Secondary	=	schoolrooms[3],
             `Upper secondary`	=	schoolrooms[4]+schoolrooms[5],
             University	=	meanval,
             Commerce = subset(buildingdata, grepl('\\(46\\)',ACTIVIDAD))$TOTAL,
             Office = sum(subset(buildingdata, grepl('\\(5[1-6]\\)|\\(93\\)',ACTIVIDAD))$TOTAL),
             Factory = sum(subset(buildingdata, grepl('\\(3[1-3]\\)',ACTIVIDAD))$TOTAL),
             Medical = subset(buildingdata, grepl('\\(62\\)',ACTIVIDAD))$TOTAL)#,
for(i in 1:length(n_venues))
  cat(paste0(names(n_venues)[i],' & ',n_venues[i],' \\\\\n'))

matlisttoplot <- matlisttosave <- list()
for(x in names(n_venues)){ # unique(trimdata$newdest)
  locale0 = subset(trimdata,newdest==x)
  localemats <- matsbyday <- list()
  for(z in destmap[names(destmap)==x]){
    locale = subset(locale0,destination==z)
    # print(z)
    overlaps = get_overlap(locale)
    localemats[[z]] = overlaps[[1]]
    matsbyday[[z]] = overlaps[[2]]
  }
  summat = setDT(do.call(rbind,localemats))
  finalmat = summat[,sum(V1)/n_venues[x]*factornorm,by=.(Var1,Var2)]
  finalmat$locale = x
  matlisttoplot[[x]] = finalmat
  
  summat = setDT(do.call(rbind,matsbyday))
  finalmat = summat[,sum(value)/n_venues[x]*factornorm,by=.(Var1,Var2,day)]
  finalmat$locale = x
  matlisttosave[[x]] = finalmat
}

mattab = do.call(rbind,matlisttosave)
setnames(mattab,c('Var1','Var2','V1'),c('Who','Whom','value'))
saveRDS(mattab, 'store/overlap.Rds')
mattab[,sum(value),by=.(Who,locale)][,max(V1),by=locale]

mattab = do.call(rbind,matlisttoplot)
setnames(mattab,c('Var1','Var2','V1'),c('Who','Whom','value'))
(overlap <- ggplot(mattab) +
  geom_tile(aes(x=Who,y=Whom,fill=log(value))) +
  facet_wrap(~locale) +
  scale_fill_viridis_c() +
  labs(x='Who',y='Whom',fill='People (log)') +
  theme_bw(base_size=8) +
  scale_x_discrete(breaks = agelabels[seq(2,20,by=2)]) +
  scale_y_discrete(breaks = agelabels[seq(2,20,by=2)]) +
  theme(axis.text.x = element_text(angle = -45, hjust = 0),
        # legend.position = 'top',
        strip.background = element_rect(fill='white'),
        panel.background = element_rect(fill = '#440154'),
        panel.grid = element_blank()))

ggsave(overlap, filename='figures/overlap.png',width=6.5)

## all: purpose #################################
purmap = c(work="Going to work",                                           
            home="Going home",                                           
            study="Going to study",                                           
            recreation="Shopping (goods or services)",                             
            recreation="Socializing (with friends or family), sports, or recreation",
            work="Running an errand or handling administrative business",
            medical="Going to the doctor or receiving healthcare",        
            other="Other",             
            other="Attending a religious event")
trimdata[,newpur:=names(purmap)[which(purmap==purpose)],by=purpose]

get_overlap_purpose <- function(locale){
  daymats = list()
  locale[, timepoints := Map(function(start, end) seq(start, end, by = 1),starttime, endtime)]
  for(dayid in dayids){
    meltlocale = locale[P5_3==dayid, unlist(timepoints),by=.(rowid,newpur)]
    setnames(meltlocale,'V1','tp')
    meltlocale[locale[,.(rowid,agegroup,weight)],on='rowid',c('agegroup','weight'):=.(i.agegroup,i.weight)]
    localebyage = meltlocale[,sum(weight),by=.(tp,agegroup,newpur)]
    profiles = dcast(localebyage,formula=tp~agegroup+newpur,value.var='V1',fill=0)
    sdcols = colnames(profiles)[-1]
    daymats[[dayid]] = reshape2::melt(sapply(sdcols, function(v) sapply(sdcols, function(y)
      dayweights[as.numeric(dayid)]*sum( (profiles[[v]]/60/24)*
             (profiles[[y]]/subset(popweights, agegroup==strsplit(y,'_')[[1]][1])$V1))
    )))
  }
  summat = setDT(do.call(rbind,daymats))
  totaloverlap = summat[,sum(value),by=.(Var1,Var2)]
  totaloverlap
}

matlist=list()
for(x in unique(trimdata$newdest)){
  locale0 = subset(trimdata,newdest==x&newpur%in%c('study','work','recreation'))
  if(nrow(locale0)>0){
    localemats = list()
    for(z in destmap[names(destmap)==x]){
      locale = subset(locale0,destination==z)
      if(nrow(locale)>0)
        localemats[[z]] = get_overlap_purpose(locale)
    }
    summat = setDT(do.call(rbind,localemats))
    finalmat = summat[,sum(V1),by=.(Var1,Var2)]
    finalmat$locale = x
    matlist[[x]] = finalmat
  }
}


mattab = setDT(subset(do.call(rbind,matlist),!locale%in%c('home','other')))
mattab[,whoage:=strsplit(as.character(Var1),'_')[[1]][1],by=Var1]
mattab[,whomage:=strsplit(as.character(Var2),'_')[[1]][1],by=Var2]
mattab[,whopurpose:=strsplit(as.character(Var1),'_')[[1]][2],by=Var1]
mattab[,whompurpose:=strsplit(as.character(Var2),'_')[[1]][2],by=Var2]
# mattab[, Var2:=factor(Var2,levels=sort(levels(mattab$Var2)))]
# setorder(mattab, Var2)
ggplot(subset(mattab,(V1)>0.05)) +
  geom_tile(aes(x=whoage,y=Var2,fill=log10(V1))) +
  facet_grid(locale~whopurpose) +
  scale_fill_gradient2(high='hotpink',mid = 'white',low='midnightblue',midpoint=log10(0.05)) +
  labs(x='Who',y='Whom') +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

whomtotal = mattab[,sum(V1), by=.(whomage, whoage, whopurpose, locale)]
whomtotal[,whomage:=factor(whomage,levels=agelabels)]
whomtotal[,whoage:=factor(whoage,levels=agelabels)]
ggplot(subset(whomtotal,(V1)>0.0)) +
  geom_tile(aes(x=whoage,y=whomage,fill=log(V1))) +
  facet_grid(locale~whopurpose) +
  scale_fill_gradient2(high='hotpink',mid = 'white',low='white',midpoint=log(0.005)) +
  labs(x='Who',y='Whom') +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

## mode of transport ###############

modemap = c(`01`='Automóvil',
  `02`='Colectivo/Micro',
  `03`='Taxi (App internet)',
  `04`='Taxi (sitio, calle u otro)',
  `05`='Metro',
  `06`='Autobús RTP o M1',
  `07`='Bicicleta',
  `08`='Autobús',
  `09`='Moto',
  `10`='Trolebús',
  `11`='Metrobús o Mexibús',
  `12`='Tren ligero',
  `13`='Tren suburbano',
  `14`='Caminar en la calle',
  `15`='Mexicable',
  `16`='Bicitaxi',
  `17`='Mototaxi',
  `18`='Transporte escolar',
  `19`='Transporte de personal', 
  `20`='Otro' )

pt = c('02','05','06','08','10','11','12','13','15','18')

trimdatapt = copy(trimdata)
trimdatapt[, starttime := clock_minutes(P5_9_1, P5_9_2)]
trimdatapt[, endtime   := clock_minutes(P5_10_1, P5_10_2)]
# trimdatapt[,starttime:=as.numeric(seconds(tohour(P5_9_1) + tominute(P5_9_2)))/60/60]
# trimdatapt[,endtime:=as.numeric(seconds(tohour(P5_10_1) + tominute(P5_10_2)))/60/60]
trimdatapt[endtime<starttime,endtime:=endtime+1440]
trimdatapt[,duration:=endtime-starttime]
ptdata = subset(trimdatapt,duration>0)

# matlist=list()
localemats = list()
for(x in pt){
  colname = paste0('P5_14_',x)
  locale = ptdata[ptdata[[colname]]==1,]
  # locale[,timepoints:=list(list(round(seq(starttime,endtime,by=1/60),3))),by=.(starttime,endtime)]
  locale[, timepoints := Map(function(start, end) seq(start, end, by = 1),starttime, endtime)]
  localebyage = locale[,unlist(timepoints),by=agegroup]
  # ggplot(localebyage) +
  #   geom_histogram(aes(x=V1,fill=agegroup),alpha=.3,position='identity')
  profiles = dcast(localebyage[,.N,by=.(V1,agegroup)],formula=V1~agegroup,value.var='N',fill=0)
  sdcols = colnames(profiles)[-1]
  localemats[[x]] = reshape2::melt(sapply(sdcols, function(v) sapply(sdcols, function(y)
    sum(profiles[[v]]*profiles[[y]])/60/24/subset(popsizes, agegroup==y)$N
  )))
}
summat = setDT(do.call(rbind,localemats))
finalmat = summat[,sum(value),by=.(Var1,Var2)]

ggplot(finalmat) +
  geom_tile(aes(x=Var1,y=Var2,fill=(V1))) +
  scale_fill_viridis_c() +
  labs(x='Who',y='Whom')


## how many journeys use multiple modes?
sdcols = paste0('P5_14_',pt)
ptdata[,lapply(.SD,function(x)lapply(.SD,function(y)sum(y==1&x==1))),.SDcols = sdcols]

## trip stage data ######################

transdata = setDT(read.dbf('data/bd_eod_2017_dbf/TTRANSPORTE.DBF'))
##!! endtime does not always match. therefore use start time only.
transdata[trimdatapt,on='ID_VIA',c('starttime','firstendtime','agegroup','weight'):=.(i.starttime, i.endtime, i.agegroup,i.weight)]
transdata[,rowid:=1:nrow(transdata)]
transdata[,anypt:=any(P5_14%in%pt),by=ID_VIA]
transdata[,hr:=as.numeric(seconds(tohour(P5_16_1_1)))/60/60, by=P5_16_1_1]
transdata[,mn:=as.numeric(seconds(tominute(P5_16_1_2)))/60, by=P5_16_1_2]
transdata[,endtime:=starttime + sum(60*hr + mn), by=ID_VIA]

transdata1 = subset(transdata, firstendtime>starttime | endtime<1440)
transdata1[endtime>1440,endtime:=firstendtime, by=ID_VIA]

transdata2 = subset(transdata1,anypt&starttime<1440)
##!! manual fixes: missing stage 1
transdata2[ID_VIA%in%c(160452,160454)&P5_14=='05', P5_16:='01']
transdata2[, stage_number := factonum(P5_16)]
setorder(transdata2, ID_VIA, stage_number)
transdata2[, stageid := seq_len(.N), by = ID_VIA]
# transdata2[,stageid:=base::order(factonum(P5_16)),by=ID_VIA]
# setorder(transdata2, ID_VIA, stageid)

## fill missing via walking
transdata2[,nstages:=.N,by=ID_VIA]
transdata2[,nwalk:=sum(P5_14=='14'),by=ID_VIA]
transdata2[, toreplace:=P5_16_1_1==99&nwalk==nstages-1]
transdata2[,walktime:=0]
samplevals = with(subset(transdata2,P5_14=='14'&P5_16_1_1!=99&P5_16_1_2!=99), mn)
while(sum(transdata2$toreplace)>0){
  nsample = nrow(transdata2[toreplace&P5_14==14,])
  transdata2[toreplace==T&P5_14==14, mn:=sample(samplevals, nsample, replace=T)]
  transdata2[toreplace==T, walktime:=sum(mn[P5_14==14]),by=ID_VIA]
  transdata2[toreplace==T, hr:=0]
  transdata2[toreplace==T&P5_14!=14, mn:=(endtime - starttime) - walktime]
  transdata2[,toreplace:=((sum(mn) > (endtime - starttime + 1e-6)) | (any(mn<0)))&toreplace, by=ID_VIA]
}

transdata2[,newend:=starttime + cumsum(60*hr+mn),by=ID_VIA]
# transdata2[,newstart:=newend[pmax(stageid-1,1)],by=ID_VIA]
# transdata2[stageid==1,newstart:=starttime,by=ID_VIA]
transdata2[, newstart := shift(newend), by = ID_VIA]
transdata2[stageid == 1, newstart := starttime]
subset(transdata2,newend>1440&endtime-starttime>1)
subset(transdata2,ID_VIA==531343)
subset(transdata2,ID_VIA==259)
subset(transdata2,ID_VIA==439)

transdata3 = subset(transdata2,P5_14%in%pt)
transdata3[,duration:=newend-newstart]
ptdata = subset(transdata3,duration>0&duration<1440)
# subset(transdata3,duration<=0)

get_pt_overlap = function(locale){
  daymats = list()
  locale[, timepoints := Map(function(start, end) seq(start, end, by = 1),newstart, newend)]
  # locale[,timepoints:=list(list(round(seq(newstart,newend,by=1/60),3))),by=.(newstart,newend)]
  for(dayid in dayids){
    meltlocale = locale[P5_3==dayid, unlist(timepoints),by=rowid]
    setnames(meltlocale,'V1','tp')
    meltlocale[locale[,.(rowid,agegroup,weight)],on='rowid',c('agegroup','weight'):=.(i.agegroup,i.weight)]
    localebyage = meltlocale[,sum(weight),by=.(tp,agegroup)]
    profiles = dcast(localebyage,formula=tp~agegroup,value.var='V1',fill=0)
    sdcols = colnames(profiles)[-1]
    daymats[[dayid]] = reshape2::melt(sapply(sdcols, function(v) sapply(sdcols, function(y)
      dayweights[as.numeric(dayid)] * sum( (profiles[[v]]/60/24)*
                                             (profiles[[y]]/subset(popweights, agegroup==y)$V1))
    )))
    daymats[[dayid]]$day = c('Weekday','Weekend day')[as.numeric(dayid)]
  }
  summat = setDT(do.call(rbind,daymats))
  totaloverlap = summat[,sum(value),by=.(Var1,Var2)]
  list(totaloverlap, summat)
}

localemats <- matsbyday <- list()
for(x in pt){
  locale = subset(ptdata, P5_14==x)
  overlaps = get_pt_overlap(locale)
  localemats[[x]] = overlaps[[1]]
  matsbyday[[x]] = overlaps[[2]]
}
summat = setDT(do.call(rbind,matsbyday))
finalmat = summat[,sum(value),by=.(Var1,Var2,day)]
setnames(finalmat,c('Var1','Var2','V1'),c('Who','Whom','value'))
saveRDS(finalmat,file='store/ptoverlap.Rds')

summat = setDT(do.call(rbind,localemats))
finalmat = summat[,sum(V1),by=.(Var1,Var2)]
setnames(finalmat,c('Var1','Var2','V1'),c('Who','Whom','value'))
(ptoverlap = ggplot(finalmat) +
  geom_tile(aes(x=Who,y=Whom,fill=(value))) +
  scale_fill_viridis_c() +
  labs(x='Who',y='Whom',fill='People') +
  theme_bw(base_size = 15) +
  theme(axis.text.x = element_text(angle=45, hjust=1)))
ggsave(ptoverlap, filename='figures/ptoverlap.png', width=7)

## time spent commuting ################

summary(subset(trimdatapt, purpose=='Going to work'&P5_3==1)$duration)
summary(subset(trimdatapt, purpose=='Going to work'&P5_3==2)$duration)
nrow(subset(trimdatapt, purpose=='Going to work'&P5_3==1))
nrow(subset(trimdatapt, purpose=='Going to work'&P5_3==2))

summary(subset(trimdatapt, newpur=='work'&P5_3==1)$duration)
summary(subset(trimdatapt, newpur=='work'&P5_3==2)$duration)
length(subset(trimdatapt, newpur=='work'&P5_3==1)$duration)
length(subset(trimdatapt, newpur=='work'&P5_3==2)$duration)

# For example, in Mexico City, the average number of hours spent working in a weekday is 8.5 (IQR 6.8--10.5, N=74,696) whereas for Mexico as a whole it is 7.2 (IQR 5--9, N=42,414).
# In Mexico City, the average number of hours spent working on a Saturday is 8.1 (IQR 5.9--10.3, N=37,916) whereas for Mexico as a whole (considering the whole weekend) it is 5.2 (IQR 4--7.5, N=28,306).
# For example, in Mexico City, the average number of hours spent working in a weekday is 7.5 (IQR 6--9.5, N=1,239) whereas for Mexico as a whole it is 7.2 (IQR 5--9, N=42,414).
# In Mexico City, the average number of hours spent working on a weekend is 5.9 (IQR 5--8, N=669) whereas for Mexico as a whole it is 5.2 (IQR 4--7.5, N=28,306).
# The average time spent commuting on a weekday is 1.3 hours in Mexico City (IQR 0.4--2) compared to 0.8 (0.2--1) in Mexico as a whole.
# The average time spent commuting on a weekend day is 0.9 hours in Mexico City (IQR 0.25--1.2) compared to 0.6 (0.2--0.75) in Mexico as a whole.

## hh data ########################################

paste0(length(unique(trimdata$ID_VIA)), ' trips from ',length(unique(trimdata$ID_SOC)), ' individuals')

paste0(length(unique(trimdem$ID_SOC)), ' individuals from ',length(unique(trimdem$ID_HOG)), ' households')
summary(trimdem[,.N,by=ID_HOG])

sdcols = as.character(levels(popsizes$agegroup))
trimdem[, c(sdcols) := lapply(sdcols, function(x) sum(agegroup==x)),by=ID_HOG]
averageperhousehold = unique(trimdem[,.(.SD, ID_HOG), .SDcols = sdcols])[,lapply(.SD,mean)]

hhstructure = trimdem[, lapply(.SD, mean), by=agegroup, .SDcols = sdcols]
##!! need to remove diagonal
mattoplot = setDT(reshape2::melt(hhstructure, id.vars='agegroup'))

mattoplot[agegroup==variable, value:=value-1]
ggplot(mattoplot) +
  geom_tile(aes(x=factor(agegroup,levels=agelabels),y=factor(variable,levels=agelabels),fill=(value))) +
  scale_fill_viridis_c() +
  labs(x='Who',y='Whom')


## jarvis ##################

# uk
round(c(1.3, 1.8)/4.6*100)
# be 
round(c(1.3, 2.1)/5.5*100)
# nl
round(c(1.4,3.3)/8.8*100)
# ch
round(c(1.3,1.9)/5.4*100)

# uk
round(c(2.5, 8.6)/13*100)
# be 
round(c(2.2, 5.5)/10.5*100)
# nl
round(c(2.6,8.2)/14.8*100)
# ch
round(c(2.1,3.9)/9.1*100)
