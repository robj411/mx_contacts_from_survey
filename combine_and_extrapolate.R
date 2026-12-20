library(data.table)
library(ggplot2)

# ptoverlapfile = 'store/ptoverlap.Rds'
overlapfile = 'store/overlap.Rds'
timeratiofile = 'store/timeratios.Rds'
hhfile = 'store/hhcontacts.Rds'
hhpopsizesfile = 'store/cenpopsizes.Rds'

# create files if they don't exist
if(!file.exists(overlapfile))
  source('mx_travel_survey.R')
  
if(!file.exists(timeratiofile))
  source('mx_timeuse_survey.R')

if(any(!file.exists(c(hhfile, hhpopsizesfile))))
  source('mxcensus.R')

# open saved files
# ptoverlap = readRDS(ptoverlapfile)
overlap = readRDS(overlapfile)
timeratios = readRDS(timeratiofile)
hh = readRDS(hhfile)
popsizes = readRDS(hhpopsizesfile)
setnames(timeratios,'value','timeweight')
ages_to_keep = popsizes$agegroup[popsizes$V2<=80]
ages_to_group = popsizes$agegroup[popsizes$V2>80]

## adjustments to imports
# create youngest age groups - time ratio
youngest <- timeratios[agegroup == "(10,15]"]
infantsratio  <- copy(youngest)
childrenratio <- copy(youngest)
infantsratio[, agegroup := "[0,5]"]
childrenratio[, agegroup := "(5,10]"]
extraratio <- rbind(infantsratio, childrenratio, timeratios)

# assign all educational locations to school
schooltypes = readRDS('store/schooltypes.Rds')
overlap[locale%in%schooltypes,locale:='School']
alloverlap <- overlap[, .(value = sum(value)), by=.(Who, Whom, day, locale)]
  
# align age groups
alloverlap[Who=='(95,97]',Who:='(95,100]']
alloverlap[Whom=='(95,97]',Whom:='(95,100]']

# get population sizes up to 100
popsizeforsurveys = popsizes[agegroup%in%alloverlap$Who,]
popsizeforsurveys[agegroup=='(95,100]',N:=sum(popsizes[V2>95,N])]

newagelabels = c(ages_to_keep, '(80,119]')

## computation variables ######################
# Household contacts
popsizes[,newage:=agegroup]
popsizes[agegroup%in%ages_to_group,newage:='(80,119]']
pop17 = popsizes[,sum(N),by=newage]
hhcontacts = hh[,sum(value),by=Who]
stopifnot(identical(as.character(hhcontacts$Who),
                    as.character(pop17$newage)))
popavhh = sum(hhcontacts$V1*pop17$V1)/sum(pop17$V1)
saveRDS(pop17,'store/pop17.Rds')

# joining objects
localemap = c(`Transport hub`='Commuting',
              `School`=NA,
              `Commerce`=NA,
              `Office`='Working',
              `Another residence`='Socialising',
              `Cultural`='In museums etc',          
              `Factory`='Working',        
              `Restaurant`='Socialising',
              `Sport facility`='Sports', 
              `Public space`='In stadiums/parks',     
              `Medical`=NA,
              `Religious site`='Religious activities',
              `Construction site`='Working', 
              `Other services`=NA,
              `Public transport`='Commuting')
for(i in 1:length(localemap))
  cat(paste0(names(localemap)[i],' & ',localemap[i],' \\\\\n'))

alloverlap[,activity:=localemap[locale],by=locale]

allplaces = unique(alloverlap$locale)

# sample parameters
set.seed(1)
nsamples = max(extraratio$sample)

draw_multiplier <- function(n, armean, cv) {
  sigma <- sqrt(log(1+cv^2))
  rlnorm(n, meanlog = log(armean) - sigma^2 / 2,
         sdlog = sigma)
}

# school weights from https://en.www.inegi.org.mx/app/cuadroentidad/cdmx/2018/06/6_8
schooldata = setDT(readODS::read_ods('data/schools.ods', sheet = 2))
for(i in 1:nrow(schooldata))
  cat(paste0(schooldata$Level[i],' & ',schooldata$Schools[i],' & ',schooldata$Classrooms[i],' \\\\\n '))
meanval = schooldata[!Level%in%c('Total','Preescolar'), sum(1/`Rooms per school`*Schools)/sum(Schools)]
sdval = schooldata[!Level%in%c('Total','Preescolar'), sqrt(sum((1/`Rooms per school` - meanval)^2*Schools)/sum(Schools))]
cv = 2*sdval/meanval

location_weight_samples = as.data.frame(sapply(allplaces, function(x) draw_multiplier(nsamples, armean = 1, cv = cv)))
# location_weight_samples$School = draw_multiplier(nsamples, armean = meanval, cv = cv)

bounds <- qlogis(c(0.30, 0.80))
hh_fraction <- plogis(rnorm(nsamples,mean = mean(bounds),sd   = diff(bounds) / (2 * qnorm(0.975))))
location_weight_samples$Household = hh_fraction
saveRDS(location_weight_samples, 'store/location_weight_samples.Rds')

contactmatrix <- list()
for(i in 1:nsamples){
  # parameters (to sample)
  contact_scalar = c(#`Transport hub`=1,
                `School`=location_weight_samples$School[i],
                `Commerce`=location_weight_samples$Commerce[i],
                `Office`=location_weight_samples$Office[i],
                # `Another residence`=1,
                `Cultural`=location_weight_samples$Cultural[i],          
                `Factory`=location_weight_samples$Factory[i],        
                `Restaurant`=location_weight_samples$Restaurant[i],
                `Sport facility`=location_weight_samples$`Sport facility`[i], 
                # `Public space`=1,     
                `Medical`=location_weight_samples$Medical[i],
                `Religious site`=location_weight_samples$`Religious site`[i]) #,
                # `Construction site`=1, 
                # `Other services`=1,
                # `Public transport`=1)
  
  # scale travel by timeuse
  alloverlap[extraratio[sample==i,],on=c('activity','day','Who'='agegroup'),allow.cartesian=TRUE,'whoweight':=i.timeweight]
  alloverlap[extraratio[sample==i,],on=c('activity','day','Whom'='agegroup'),allow.cartesian=TRUE,'whomweight':=i.timeweight]
  alloverlap[is.na(whoweight),whoweight:=1]
  alloverlap[is.na(whomweight),whomweight:=1]

  # collapse to right age groups
  alloverlap[,lweight:=contact_scalar[locale],by=locale]
  summed = alloverlap[,sum(value*whoweight*whomweight*lweight),by=.(Who,Whom)]
  summed[,newwhom:=Whom]
  summed[Whom%in%ages_to_group,newwhom:='(80,119]']
  newsum = summed[,sum(V1),by=.(Who,newwhom)]
  newsum[popsizeforsurveys,on=c('Who'='agegroup'),c('N','newwho'):=.(i.N,i.agegroup)]
  newsum[,newwho:=Who]
  newsum[Who%in%ages_to_group,newwho:='(80,119]']
  mat <- newsum[, .(value = sum(N * V1) / sum(N)),    by = .(newwho, newwhom)  ]
  setnames(mat,c('newwho','newwhom'),c('Who','Whom'))
  
  # precompute average contacts to weight join to hh
  outsidecontacts = mat[,sum(value),by=Who]
  stopifnot(identical(as.character(outsidecontacts$Who),
                      as.character(pop17$newage)))
  popavoutside = sum(outsidecontacts$V1*pop17$V1)/sum(pop17$V1)
  joinweight = (1 - hh_fraction[i]) / hh_fraction[i] * popavhh / popavoutside
  mat[,value:=value * joinweight ]

  # join to Household via weight
  hhi <- copy(hh)
  # hhi$value = hhweight*hh$value
  cm = rbind(mat, hhi)[,sum(value),by=.(Who,Whom)]
  # cm[,Who:=factor(Who,levels=newagelabels),by=Who]
  # cm[,Whom:=factor(Whom,levels=newagelabels),by=Whom]
  # setorder(cm, Who, Whom)
  contactmatrix[[i]] = cm
}
saveRDS(contactmatrix,'store/contactmatrices.Rds')
for(i in 1:20)
print(ggplot(contactmatrix[[i]]) +
  geom_tile(aes(x=factor(Who,levels=newagelabels),y=factor(Whom,levels=newagelabels),fill=log(V1))) +
  # facet_wrap(~locale) +
  scale_fill_viridis_c() +
  labs(x='Who',y='Whom',fill='People (log)',title=i) +
  theme_bw(base_size=8) +
  scale_x_discrete(breaks = newagelabels[seq(1,17,by=2)]) +
  scale_y_discrete(breaks = newagelabels[seq(1,17,by=2)]) +
  theme(axis.text.x = element_text(angle = -45, hjust = 0),
        # legend.position = 'top',
        strip.background = element_rect(fill='white'),
        panel.background = element_rect(fill = '#440154'),
        panel.grid = element_blank()))


# timeratios[alloverlap,on=c('activity','day'),allow.cartesian=TRUE]

