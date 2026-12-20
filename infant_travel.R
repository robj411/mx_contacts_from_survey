
set.seed(2)

## summarise information for households with young children #####################
# households with under 6
under5 = subset(trimdem,age<6&!ID_SOC%in%excluded_children)$ID_HOG
hh6 <- subset(trimdem,ID_HOG%in%under5)
hh6[,size:=.N,by=ID_HOG]
hh6[,idsoc:=ID_SOC]
joined = hh6[trimdata,on='ID_SOC']
workers = joined[,any(purpose%in%c('Going to work','Going to study')),by=.(idsoc,P5_3)]
workingday = dcast(workers,idsoc~P5_3,value.var='V1')
hh6[workingday,on='idsoc',c('week_worker','sat_worker'):=.(i.1,i.2)]
hh6[is.na(week_worker),week_worker:=F]
hh6[is.na(sat_worker),sat_worker:=F]
hh6[,workingdays:=week_worker+sat_worker]
hh6[,nworkers:=sum(workingdays>0,na.rm=T),by=ID_HOG]
adult_age_cutoff = 15
hh6[,adults:=sum(age>adult_age_cutoff,na.rm=T),by=ID_HOG]
hh6[,all_adults:=paste0(as.character(idsoc)[age>adult_age_cutoff],collapse='.'),by=ID_HOG]
hh6[,candidate_adults:=paste0(as.character(idsoc)[workingdays==0&age>adult_age_cutoff],collapse='.'),by=ID_HOG]
hh6[,weekday_adults:=paste0(as.character(idsoc)[week_worker==F&age>adult_age_cutoff],collapse='.'),by=ID_HOG]
hh6[,weekend_adults:=paste0(as.character(idsoc)[sat_worker==F&age>adult_age_cutoff],collapse='.'),by=ID_HOG]

## allocate all children to one adult in the household per day #####################
children = subset(hh6,age<6&adults>0)
print(nrow(subset(hh6,age<6&adults==0)))
children[candidate_adults==''&weekday_adults==''&weekend_adults=='', adult:=sample(strsplit(all_adults,'\\.')[[1]],1),by=ID_HOG]
children[candidate_adults!='', adult:=sample(strsplit(candidate_adults,'\\.')[[1]],1),by=ID_HOG]
children[!is.na(candidate_adults), c('week_adult','weekend_adult'):=as.integer(adult)]
children[is.na(week_adult)&weekday_adults!='', week_adult:=as.integer(sample(strsplit(weekday_adults,'\\.')[[1]],1)),by=ID_HOG]
children[is.na(weekend_adult)&weekend_adults!='', weekend_adult:=as.integer(sample(strsplit(weekend_adults,'\\.')[[1]],1)),by=ID_HOG]
children[is.na(week_adult), week_adult:=weekend_adult]
children[is.na(weekend_adult), weekend_adult:=week_adult]
# subset(children, is.na(week_adult)|is.na(weekend_adult))
children[,attendschool:=ifelse(age>2,rbinom(1,p=fractionschool,size=1),0),by=idsoc]


## copy trips for under 5s ##############################
## school
subset(children,attendschool==1)$ID_SOC
schooltrip_households = subset(children,attendschool==1)[,.(ID_HOG,ID_SOC,age,weight)]
# plot(table(subset(trimdata,destination=='Preschool'&purpose=='Dropping off or picking up someone'&P5_3==1)$tripendtime/60))
outward_tripids = subset(trimdata,destination=='Preschool'&purpose=='Dropping off or picking up someone'&P5_3==1&tripendtime/60<12)
return_tripids = subset(trimdata,destination=='Preschool'&purpose=='Dropping off or picking up someone'&P5_3==1&tripendtime/60>=12)
unhog = unique(schooltrip_households$ID_HOG)
schooltrip_households_out = sample(outward_tripids$ID_VIA,size=length(unhog),replace=T)
schooltrip_households_ret = sample(return_tripids$ID_VIA,size=length(unhog),replace=T)
schooltrip_households[setDT(data.frame(ID_HOG=unhog, outid = schooltrip_households_out, retid = schooltrip_households_ret)),on='ID_HOG',c('outid','retid'):=.(outid,retid)]
imputed_schooltrips = melt(schooltrip_households[,.(ID_SOC,age,weight,outid,retid)],id.vars=c('ID_SOC','age','weight'),value.name = 'ID_VIA')
imputed_schooltrips[,purpose:=ifelse(variable=='outid','Going to study','Going home'),by=variable]
imputed_schooltrips[,destination:=ifelse(variable=='outid','Preschool','Home'),by=variable]
imputed_schooltrips$variable <- NULL
imputed_schooltrips2 = copy(trimdata[match(imputed_schooltrips$ID_VIA, trimdata$ID_VIA),])
# the child is collected at the end of the trip to collect them
imputed_schooltrips2[,c('tripstarttime','tripendtime'):=.(tripendtime, 2*tripendtime-tripstarttime)]
imputed_schooltrips2$ID_SOC =  imputed_schooltrips$ID_SOC
imputed_schooltrips2$age =  imputed_schooltrips$age
imputed_schooltrips2$weight =  imputed_schooltrips$weight
imputed_schooltrips2$purpose =  imputed_schooltrips$purpose
imputed_schooltrips2$destination =  imputed_schooltrips$destination
imputed_schooltrips2$ID_VIA =  max(trimdata$ID_VIA) + 1:nrow(imputed_schooltrips2)
# make some values NA in case of future confusion
imputed_schooltrips2$EDAD <- imputed_schooltrips2$SEXO <- imputed_schooltrips2$minage <- NA
blocktime = imputed_schooltrips2[,list(min(tripstarttime),max(tripendtime)),by=ID_SOC]

##  not school
week_trips_to_copy = subset(trimdata, ID_SOC%in%children$week_adult&P5_3==1&!purpose%in%c('Going to work','Going to study')&!origin%in%c('Office','Factory or workshop','Construction site'))
weekend_trips_to_copy = subset(trimdata, ID_SOC%in%children$weekend_adult&P5_3==2&!purpose%in%c('Going to work','Going to study')&!origin%in%c('Office','Factory or workshop','Construction site'))
imputed_trips = melt(children[,.(ID_SOC,age,weight,week_adult,weekend_adult)], id.vars=c('ID_SOC','age','weight'), value.name='adult_ID_SOC')
imputed_trips[,P5_3:=as.factor(ifelse(variable=='week_adult',1,2)),by=variable]
imputed_trips$variable <- NULL

imputed_trips2 = imputed_trips[rbind(week_trips_to_copy, weekend_trips_to_copy),on=c('adult_ID_SOC'='ID_SOC','P5_3'),allow.cartesian=TRUE]
imputed_trips2$age <- imputed_trips$age[match(imputed_trips2$ID_SOC, imputed_trips$ID_SOC)]
imputed_trips2$weight <- imputed_trips$weight[match(imputed_trips2$ID_SOC, imputed_trips$ID_SOC)]
imputed_trips2$ID_VIA =  max(imputed_schooltrips2$ID_VIA) + 1:nrow(imputed_trips2)
# make some values NA in case of future confusion
imputed_trips2$EDAD <- imputed_trips2$SEXO <- imputed_trips2$minage <- NA
imputed_trips2$adult_ID_SOC <- imputed_trips2$i.age <- imputed_trips2$i.weight <- NULL
# cut out blocked trips
imputed_trips2[blocktime,on='ID_SOC',c('min','max'):=.(V1,V2)]
imputed_trips3 = subset(imputed_trips2, is.na(min) | tripstarttime > max | tripendtime < min | P5_3==2)
imputed_trips3$min <- imputed_trips3$max <- NULL

setcolorder(imputed_trips3, colnames(imputed_schooltrips2))

all_imputed = rbind(imputed_schooltrips2, imputed_trips3)
setorder(all_imputed, ID_SOC, tripstarttime)

nvialevels = levels(trimdata$N_VIA)
# all_imputed[,N_VIA:=nvialevels[1:length(N_VIA)],by=ID_SOC]
setorder(all_imputed, ID_SOC, P5_3, tripstarttime)
all_imputed[, N_VIA := seq_len(.N), by=.(ID_SOC, P5_3)]

trimdata = rbind(trimdata,all_imputed)
