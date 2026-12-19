## time-use survey #########################################
source('common_vars_and_functions.R')
library(survey)

set.seed(0) 

enut = setDT(read.csv('data/enut_2024_bd_csv/tmodulo.csv'))
enut[,weight:=FAC_PER/mean(FAC_PER)]
enut[,age:=factonum(EDAD_V),by=EDAD_V]
enut[,agegroup:=cut(age, agecuts, include.lowest=T)]
agelabels = levels(enut$agegroup)
enut[,cdmx:=CVE_ENT==9,by=CVE_ENT]

enut_min_age = min(enut$age)
enut_max_age = max(enut$age)

tableages <- enut[, .(N = sum(FAC_PER, na.rm = TRUE)),by = .(age, agegroup)]
tableages[, ageweight := N / sum(N), by = agegroup]
setorder(tableages, age)
ageweights = tableages$ageweight
agegroupalloc = ceiling(c(enut_min_age:enut_max_age)/5)

## model national ratio ########################

national_ratio = function(des, fit, activity){
  # arrays to feed into model for those in CDMX and those outside
  nd_C <- data.frame(EDAD_V = enut_min_age:enut_max_age,cdmx = T)
  nd_O <- data.frame(EDAD_V = enut_min_age:enut_max_age,cdmx = F)
  
  # p: survey-weighted CDMX population share at each matching age
  fit_p <- survey::svyglm(cdmx ~ splines::ns(EDAD_V, df = 4),design = des,family = quasibinomial())
  # p = CDMX population share at each age
  p <- as.numeric(predict(fit_p,newdata = nd_C,type = "response"))
  
  # evaluate model for array values - each has one value per age
  tt <- delete.response(terms(fit))
  XC <- model.matrix(tt, nd_C)
  XO <- model.matrix(tt, nd_O)
  
  # sample values
  B <- 5000
  # coefficients drawn from normal, whose mean and covar come from the model fit
  beta_draws <- MASS::mvrnorm(n = B,mu = coef(fit),Sigma = vcov(fit))
  # multiply model matrices by coefficients to get realisations
  # Rows = ages; columns = joint draws
  mu_C <- exp(XC %*% t(beta_draws))
  mu_O <- exp(XO %*% t(beta_draws))
  # weight by age to add together values to get country totals
  mu_MX <- sweep(mu_C, 1, p, "*") + sweep(mu_O, 1, 1 - p, "*")
  # aggregate to age groups
  mu_MX_ag = sweep(mu_MX, 1, ageweights, "*")
  mu_C_ag = sweep(mu_C, 1, ageweights, "*")
  mu_MX_ags = t(sapply(unique(agegroupalloc), function(x) apply(mu_MX_ag[agegroupalloc==x,], 2, sum)))
  mu_C_ags = t(sapply(unique(agegroupalloc), function(x) apply(mu_C_ag[agegroupalloc==x,], 2, sum)))
  # the ratio we want is values for CDMX divided by values for MX
  scale_draws <- mu_MX_ags / mu_C_ags
  rownames(scale_draws) = unique(agegroupalloc)
  ratios = setDT(reshape2::melt(scale_draws))
  colnames(ratios)[1:2] = c('agegroup','sample')
  return(ratios)
}

## model time use ##########################################

yaxislabel = c(`weekdur`='Weekday',`weekenddur`='Weekend day')
variables = names(yaxislabel)

timedifference = function(enut, activity = ''){
  des <- survey::svydesign(
    ids     = ~UPM_DIS,
    strata  = ~EST_DIS,
    weights = ~FAC_PER,
    nest    = TRUE,
    data    = enut
  )
  ndlist <- ratios_list <- list()
  for(variable in variables){
    form = paste0(variable, ' ~ splines::ns(EDAD_V, df = 4) * cdmx')
    fit <- survey::svyglm(
      formula = as.formula(form),
      design = des,
      family = quasipoisson(link = "log")
    )
    v <- des$variables
    nd <- expand.grid(
      EDAD_V = seq(enut_min_age,
                   max(v$EDAD_V, na.rm = TRUE)),
      cdmx = if (is.factor(v$cdmx)) levels(v$cdmx) else
        sort(unique(na.omit(v$cdmx)))
    )
    p <- predict(fit, newdata = nd, type = "link", se.fit = TRUE)
    eta <- as.numeric(p)
    se  <- as.numeric(survey::SE(p))
    nd$mean <- exp(eta)
    nd$lower <- exp(eta - 1.96 * se)
    nd$upper <- exp(eta + 1.96 * se)
    nd$variable = yaxislabel[variable]
    ndlist[[variable]] = nd
    
    ## ratio CDMX to country
    ratios_list[[variable]] = national_ratio(des, fit, activity)
    ratios_list[[variable]]$day = yaxislabel[variable]
  }
  ratios = do.call(rbind, ratios_list)
  ratios$activity = activity
  hours = do.call(rbind, ndlist)
  hours$activity = activity
  print(ggplot(do.call(rbind,ndlist), aes(EDAD_V, mean,colour = factor(cdmx), fill = factor(cdmx))) +
          geom_ribbon(aes(ymin = lower,ymax = upper),alpha = 0.15, colour = NA) +
          geom_line() +
          theme_bw(base_size = 15) +
          facet_wrap(~variable) +
          labs(x = "Age", y = paste0("Hours per day ",activity),colour = "CDMX", fill = "CDMX") )
  meaniqrratios = ratios[,c(.(mean=mean(value)), 
                            as.list(quantile(value,probs=c(.25,.75)))),by=.(agegroup,day,activity)]
  print(ggplot(meaniqrratios, aes(x=agegroup)) +
          geom_line(aes(y=mean)) +
          geom_ribbon(aes(ymin=`25%`,ymax=`75%`),alpha=.4) +
          labs(title=activity,x='Age',y='Ratio') +
          facet_wrap(~day) +
          theme_bw(base_size = 15)+
          labs(x = "Age", y = paste0("Relative hours per day ",activity)) 
  )
  list(hours=hours,ratios=ratios)
}

get_durations = function(timevar, checkvars, activity){
  enut[,weekdur:=(hourtosec(get(paste0(timevar,'_1')))+mintosec(get(paste0(timevar,'_2'))))/60/60/5]
  enut[,weekenddur:=(hourtosec(get(paste0(timevar,'_3')))+mintosec(get(paste0(timevar,'_4'))))/60/60/2]
  for(i in 1:length(checkvars)){
    if (activity %in% c("Working", "Commuting")) {
      enut[
        P5_2 %in% c(7, 8) | P5_7 %in% 2,
        `:=`(weekdur = 0, weekenddur = 0)
      ]
    } else {
      for (checkvar in checkvars) {
        enut[get(checkvar) %in% 2,
             `:=`(weekdur = 0, weekenddur = 0)]
      }
    }
    # enut[get(checkvars[i])==2,weekdur:=0]
    # enut[get(checkvars[i])==2,weekenddur:=0]
  }
  timedifference(enut, activity)
}

## compute #########################################

activities = list(Working=list(timevar = 'P5_8_1',
                               checkvars = c('P5_1','P5_7')),
                  Commuting=list(timevar = 'P5_9',
                                 checkvars = c('P5_1','P5_7')),
                  Sports=list(timevar = 'P6_18A',
                              checkvars = 'P6_18'),
                  `In stadiums/parks`=list(timevar = 'P6_20A_1',
                                           checkvars = 'P6_20_1'),
                  `In museums etc`=list(timevar = 'P6_20A_2',
                                        checkvars = 'P6_20_2'),
                  `Religious activities`=list(timevar = 'P6_21A_2',
                                              checkvars = 'P6_21_2'),
                  Socialising=list(timevar = 'P6_21A_4',
                                   checkvars = 'P6_21_4')
)

activitylists <- hourslist <- ratiolist <- list()
for(i in 1:length(activities)){
  activitylists[[i]] = get_durations(timevar=activities[[i]]$timevar, 
                                     checkvars=activities[[i]]$checkvars, 
                                     activity=names(activities)[i])
  hourslist[[i]] = activitylists[[i]]$hours
  ratiolist[[i]] = activitylists[[i]]$ratios
}
timeusemodel = ggplot(do.call(rbind,hourslist), aes(EDAD_V, mean,
                                                    colour = factor(cdmx), fill = factor(cdmx))) +
  geom_ribbon(aes(ymin = lower,
                  ymax = upper),
              alpha = 0.15, colour = NA) +
  geom_line() +
  theme_bw(base_size = 13) +
  facet_grid(activity~variable, scales='free') +
  labs(x = "Age", y = paste0("Hours per day"),
       colour = "CDMX", fill = "CDMX") 
ggsave(timeusemodel, filename='figures/timeusemodel.png',height=11)
allratios = setDT(do.call(rbind,ratiolist))
allratios$agegroup = agelabels[allratios$agegroup]
saveRDS(allratios,file='store/timeratios.Rds')

meaniqrratios = allratios[,c(.(mean=mean(value)), 
                          as.list(quantile(value,probs=c(.25,.5,.75)))),by=.(agegroup,day,activity)]
meaniqrratios[,ageband:=factor(agegroup,levels=agelabels),by=agegroup]
(timeratiomodel = ggplot(meaniqrratios, aes(x=ageband, y=`50%`,group=interaction(activity,day))) +
  geom_hline(aes(yintercept = 1),colour='grey',linewidth=1) +
    geom_ribbon(aes(ymin = `25%`, ymax = `75%`), alpha = 0.15, colour = NA, fill='midnightblue') +
  geom_line(colour='midnightblue') +
  theme_bw(base_size = 13) +
  scale_x_discrete(breaks = agelabels[seq(1,19,by=2)]) +
  facet_grid(activity~day, scales='free') +
  theme(axis.text.x = element_text(angle=45,hjust=1)) +
  labs(x = "Age", y = paste0("Relative hours per day")) )
ggsave(timeratiomodel, filename='figures/timeratiomodel.png',height=11,width=5)

## look at some examples ######################################
## time spent at work
checkvars <- activities$Working$checkvars
enut[,weekdur:=(as.numeric(seconds(tohour(P5_8_1_1)))+as.numeric(seconds(tominute(P5_8_1_2))))/60/60/5]
enut[,weekenddur:=(as.numeric(seconds(tohour(P5_8_1_3)))+as.numeric(seconds(tominute(P5_8_1_4))))/60/60/2]
for(i in 1:length(checkvars)){
  enut[get(checkvars[i])==2,weekdur:=0]
  enut[get(checkvars[i])==2,weekenddur:=0]
}
enut[, .(.N,sum(weight*weekdur)/sum(weight)), by=.(CVE_ENT==9)]
enut[, .(.N,sum(weight*weekenddur)/sum(weight)), by=.(CVE_ENT==9)]
timedifference(enut, 'working')

## time spent commuting
enut[,weekdur:=(as.numeric(seconds(tohour(P5_9_1)))+as.numeric(seconds(tominute(P5_9_2))))/60/60/5]
enut[,weekenddur:=(as.numeric(seconds(tohour(P5_9_3)))+as.numeric(seconds(tominute(P5_9_4))))/60/60/2]
enut[P5_1==2|P5_7==2,weekdur:=0]
enut[P5_1==2|P5_7==2,weekenddur:=0]
enut[, .(.N,sum(weight*weekdur)/sum(weight)), by=.(CVE_ENT==9)]
enut[, .(.N,sum(weight*weekenddur)/sum(weight)), by=.(CVE_ENT==9)]
timedifference(enut, 'commuting')

## school / time spent in class
enut[,weekdur:=(as.numeric(seconds(tohour(P6_2A_1_1_1)))+as.numeric(seconds(tominute(P6_2A_1_1_2))))/60/60/5]
enut[,weekenddur:=(as.numeric(seconds(tohour(P6_2A_1_1_3)))+as.numeric(seconds(tominute(P6_2A_1_1_4))))/60/60/2]
enut[weekdur>0, .(.N,mean(weekdur)), by=.(CVE_ENT==9)]
enut[weekenddur>0, .(.N,mean(weekenddur)), by=.(CVE_ENT==9)]
##!! not enough children

## sports/PA ##!! likely includes outside
enut[,weekdur:=(as.numeric(seconds(tohour(P6_18A_1)))+as.numeric(seconds(tominute(P6_18A_2))))/60/60/5]
enut[,weekenddur:=(as.numeric(seconds(tohour(P6_18A_3)))+as.numeric(seconds(tominute(P6_18A_4))))/60/60/2]
enut[P6_18==2,weekdur:=0]
enut[P6_18==2,weekenddur:=0]
enut[, .(.N,sum(weight*weekdur)/sum(weight)), by=.(CVE_ENT==9)]
enut[, .(.N,sum(weight*weekenddur)/sum(weight)), by=.(CVE_ENT==9)]
timedifference(enut, 'sporting')

## stadiums, parks etc
enut[,weekdur:=(as.numeric(seconds(tohour(P6_20A_1_1)))+as.numeric(seconds(tominute(P6_20A_1_2))))/60/60/5]
enut[,weekenddur:=(as.numeric(seconds(tohour(P6_20A_1_3)))+as.numeric(seconds(tominute(P6_20A_1_4))))/60/60/2]
enut[P6_20_1==2,weekdur:=0]
enut[P6_20_1==2,weekenddur:=0]
enut[, .(.N,sum(weight*weekdur)/sum(weight)), by=.(CVE_ENT==9)]
enut[, .(.N,sum(weight*weekenddur)/sum(weight)), by=.(CVE_ENT==9)]
timedifference(enut, 'in stadiums/parks')

## museums etc
enut[,weekdur:=(as.numeric(seconds(tohour(P6_20A_2_1)))+as.numeric(seconds(tominute(P6_20A_2_2))))/60/60/5]
enut[,weekenddur:=(as.numeric(seconds(tohour(P6_20A_2_3)))+as.numeric(seconds(tominute(P6_20A_2_4))))/60/60/2]
enut[P6_20_2==2,weekdur:=0]
enut[P6_20_2==2,weekenddur:=0]
enut[, .(.N,sum(weight*weekdur)/sum(weight)), by=.(CVE_ENT==9)]
enut[, .(.N,sum(weight*weekenddur)/sum(weight)), by=.(CVE_ENT==9)]
timedifference(enut, 'in museums etc')

## religious etc
enut[,weekdur:=(as.numeric(seconds(tohour(P6_21A_2_1)))+as.numeric(seconds(tominute(P6_21A_2_2))))/60/60/5]
enut[,weekenddur:=(as.numeric(seconds(tohour(P6_21A_2_3)))+as.numeric(seconds(tominute(P6_21A_2_4))))/60/60/2]
enut[P6_21_2==2,weekdur:=0]
enut[P6_21_2==2,weekenddur:=0]
enut[, .(.N,sum(weight*weekdur)/sum(weight)), by=.(CVE_ENT==9)]
enut[, .(.N,sum(weight*weekenddur)/sum(weight)), by=.(CVE_ENT==9)]
timedifference(enut, 'doing religion')

## social/parties (including online)
enut[,weekdur:=(as.numeric(seconds(tohour(P6_21A_4_1)))+as.numeric(seconds(tominute(P6_21A_4_2))))/60/60/5]
enut[,weekenddur:=(as.numeric(seconds(tohour(P6_21A_4_3)))+as.numeric(seconds(tominute(P6_21A_4_4))))/60/60/2]
enut[P6_21_4==2,weekdur:=0]
enut[P6_21_4==2,weekenddur:=0]
enut[, .(.N,sum(weight*weekdur)/sum(weight)), by=.(CVE_ENT==9)]
enut[, .(.N,sum(weight*weekenddur)/sum(weight)), by=.(CVE_ENT==9)]
timedifference(enut, 'socialising')





