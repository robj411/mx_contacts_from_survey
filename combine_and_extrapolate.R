library(data.table)
library(ggplot2)

# source('mx_timeuse_survey.R')
# source('mx_travel_survey.R')
# source('mxcensus.R')

# open saved files
ptoverlap = readRDS('ptoverlap.Rds')
overlap = readRDS('overlap.Rds')
timeratios = readRDS('timeratios.Rds')
setnames(timeratios,'value','localeweight')
hh = readRDS('hhcontacts.Rds')
popsizes = readRDS('cenpopsizes.Rds')
ages_to_keep = popsizes$agegroup[popsizes$V2<=80]
ages_to_group = popsizes$agegroup[popsizes$V2>80]

youngest <- timeratios[agegroup == "(10,15]"]
infantsratio  <- copy(youngest)
childrenratio <- copy(youngest)
infantsratio[, agegroup := "[0,5]"]
childrenratio[, agegroup := "(5,10]"]
extraratio <- rbind(timeratios, infantsratio, childrenratio)

infantsoverlap = subset(overlap,locale=='School'&Who=='(5,10]'&Who==Whom)
infantsoverlap[,Who := '[0,5]']
infantsoverlap[,Whom := '[0,5]']
ptoverlap$locale <- 'Public transport'
alloverlap = rbind(overlap, ptoverlap, infantsoverlap)

alloverlap[Who=='(95,97]',Who:='(95,100]']
alloverlap[Whom=='(95,97]',Whom:='(95,100]']
newagelabels = c(ages_to_keep, '(80,119]')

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

alloverlap[,activity:=localemap[locale],by=locale]

contactmatrix <- list()
for(i in 1:5000){
  # parameters (to sample)
  localeweight = c(`Transport hub`=1,
                `School`=1,
                `Commerce`=1,
                `Office`=1,
                `Another residence`=1,
                `Cultural`=1,          
                `Factory`=1,        
                `Restaurant`=1,
                `Sport facility`=1, 
                `Public space`=1,     
                `Medical`=1,
                `Religious site`=1,
                `Construction site`=1, 
                `Other services`=1,
                `Public transport`=1)
  hhweight = 1
  
  # scale travel by timeuse
  alloverlap[extraratio[sample==i,],on=c('activity','day','Who'='agegroup'),allow.cartesian=TRUE,'whoweight':=i.localeweight]
  alloverlap[extraratio[sample==i,],on=c('activity','day','Whom'='agegroup'),allow.cartesian=TRUE,'whomweight':=i.localeweight]
  alloverlap[is.na(whoweight),whoweight:=1]
  alloverlap[is.na(whomweight),whomweight:=1]

  # collapse to right age groups
  alloverlap[,lweight:=localeweight[locale],by=locale]
  summed = alloverlap[,sum(value*whoweight*whomweight*lweight),by=.(Who,Whom)]
  summed[,newwhom:=Whom]
  summed[Whom%in%ages_to_group,newwhom:='(80,119]']
  newsum = summed[,sum(V1),by=.(Who,newwhom)]
  newsum[,newwho:=Who]
  newsum[popsizes,on=c('Who'='agegroup'),'N':=i.N]
  newsum[Who%in%ages_to_group,newwho:='(80,119]']
  mat <- newsum[, .(value = sum(N * V1) / sum(N)),    by = .(newwho, newwhom)  ]
  setnames(mat,c('newwho','newwhom'),c('Who','Whom'))

  # join to household via weight
  hhi <- copy(hh)
  hhi$value = hhweight*hh$value
  contactmatrix[[i]] = rbind(mat, hhi)[,sum(value),by=.(Who,Whom)]
}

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

