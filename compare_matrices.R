source('common_vars_and_functions.R')

paramfile = 'store/location_weight_samples.Rds'
pop17file = 'store/pop17.Rds'
cmfile = 'store/contactmatrices.Rds'

if(any(!file.exists(c(pop17file, cmfile, paramfile)))){
  source('combine_and_extrapolate.R')
}else{
  contactmatrix = readRDS(cmfile)
  pop17 = readRDS(pop17file)
  newagelabels = pop17$newage
  location_weight_samples = readRDS(paramfile)
  nsamples = nrow(location_weight_samples)
}

conmat = list()
conmat$other = read.csv('data/conmat/MEX_other_2015.csv')
conmat$work = read.csv('data/conmat/MEX_work_2015.csv')
conmat$school = read.csv('data/conmat/MEX_school_2015.csv')
conmat$home = read.csv('data/conmat/MEX_home_2015.csv')
conmat$all = read.csv('data/conmat/MEX_all_2015.csv')

prem = list()
load('data/prem/overall/contact_all.rdata')
load('data/prem/overall/contact_home.rdata')
load('data/prem/overall/contact_work.rdata')
load('data/prem/overall/contact_others.rdata')
load('data/prem/overall/contact_school.rdata')
prem$all = contact_all$MEX
prem$home = contact_home$MEX
prem$other = contact_others$MEX
prem$work = contact_work$MEX
prem$school = contact_school$MEX

conhometotal = apply(conmat$home[,-1],2,sum)
conhomeav = sum(conhometotal*pop17$V1)/sum(pop17$V1)
conalltotal = apply(conmat$all[,-1],2,sum)
conallav = sum(conalltotal*pop17$V1)/sum(pop17$V1)

pop17tmp = copy(pop17)
pop17tmp[newage=='(75,80]',newage:='(80,119]']
pop16 = pop17tmp[,sum(V1),by=newage]

premhometotal = apply(prem$home, 1, sum)
premhomeav = sum(premhometotal*pop16$V1)/sum(pop16$V1)
premalltotal = apply(prem$all, 1, sum)
premallav = sum(premalltotal*pop16$V1)/sum(pop16$V1)


squireall = squire::get_mixing_matrix('Mexico')
squirealltotal = apply(squireall,1,sum)
squireallav = sum(squirealltotal*pop16$V1)/sum(pop16$V1)


## balance matrices ###########################################
balance_contacts <- function(C, N) {
  stopifnot(nrow(C) == length(N), ncol(C) == length(N),
            all(is.finite(N)), all(N > 0))
  totals <- sweep(C, 1, N, "*")
  sweep((totals + t(totals)) / 2, 1, N, "/")
}

conmatall <- balance_contacts(t(conmat$all[,-1]),pop17$V1)
premall <- balance_contacts(prem$all,pop16$V1)
squireall <- balance_contacts(squire::get_mixing_matrix("Mexico"),pop16$V1)

compare_matrices = list(Conmat=conmatall,
                        Prem=premall,
                        Squire=squireall)
popcounts = list(conmat=pop17$V1,
                 prem=pop16$V1,
                 squire=pop16$V1)

## assortativity #################################
# Q-index of age assortativity \citep{Iozzi2010}
compareq = sapply(compare_matrices, function(x){
  p = x/rowSums(x)
  (sum(diag(p))-1) / (nrow(x)-1)
  })
comparefrac = c(conhomeav/conallav, premhomeav/premallav)

qassortativity = sapply(contactmatrix, function(mat){
  # x = as.matrix(dcast(mat,Who~Whom, value.var='V1')[,-1])
  wide <- dcast(mat, Who ~ Whom, value.var = "V1")
  cm <- as.matrix(
    wide[match(newagelabels, Who), ..newagelabels]
  )
  population <- pop17$V1[match(newagelabels, pop17$newage)]
  
  stopifnot(!anyNA(cm), !anyNA(population))#
  x=cm
  p = x/rowSums(x)
  (sum(diag(p))-1) / (nrow(x)-1)
})
print(round(summary(qassortativity),3))

ggplot() +
  geom_histogram(aes(x=qassortativity)) +
  geom_vline(aes(xintercept = compareq))

## seir ###########################################
epidemic <- list()
epidemic$R0 <- 2.8
epidemic$TEtoI <- 5
epidemic$TItoR <- 6.3

get_candidate_infectees <- function(contact_matrix, population) {
  
  S <- N <- population
  nStrata = length(N)
  
  # Rates
  sig1 <- 1 / epidemic$TEtoI
  g1 <- 1 / epidemic$TItoR
  
  FOIin <- contact_matrix * t(pracma::repmat(S, nStrata, 1)) / pracma::repmat(N, nStrata, 1)
  
  # force of infection from groups E (none), I (infected)
  Fmat <- matrix(0, 2 * nStrata, 2 * nStrata)
  Fmat[1:nStrata, (nStrata + 1):(2*nStrata)] <- FOIin
  
  # rate of exit from states
  ones <- matrix(1,nStrata,1)
  vvec <- c(sig1*ones, g1*ones)
  
  n <- length(vvec)
  V <- diag(vvec)
  nmat <- diag(rep(1,nStrata));
  V[(nStrata + 1):(2 * nStrata), 1:nStrata] <- -sig1*nmat
  
  NGM <- Fmat %*% Matrix::solve(V)
  ev <- eigen(NGM,only.values = T,symmetric = F) #largest in magnitude (+/-) 
  d <- ev$values
  CI <- max(Re(d))
  
  return(CI)
}

simulate_epi_model <- function(epidemic, population, contact_matrix) {
  
  S0    <- population
  t0    <- 0
  tend  <- 365
  times <- seq(t0, tend, by = 1)
  
  imported <- 1 / sum(S0) * S0
  
  CI <- get_candidate_infectees(contact_matrix,population)
  beta <- epidemic$R0 / CI
  
  # parameters shared by all models
  shared <- list(
    beta          = beta,
    TEtoI         = epidemic$TEtoI,
    TItoR         = epidemic$TItoR,
    NNs           = population,
    dimension     = length(population),
    contact_matrix= contact_matrix,
    S_init        = S0 - imported,
    E_init        = imported
  )
  
  user_params <- c(shared)
  
  mod <- gen$new(user = user_params)
  out <- mod$run(times)
  
  out
}


odinfile = "odin_SEIR.R"
gen = odin::odin(odinfile)

peak_number <- c()
together <- list()
for(i in 1:3){
  population = popcounts[[i]]
  out = simulate_epi_model(epidemic, population, compare_matrices[[i]]) 
  infected = rowSums(out[,grepl('I',colnames(out))])
  peak_day = which.max(infected)
  peak_number[i] = max(infected)
  
  agegroupings = list(`Under 20`=1:4,`Working age`=5:13,`Retirement age`=14:length(population))
  inftraj = as.data.frame(sapply(agegroupings, function(x) rowSums(out[,paste0('I[',x,']')])/sum(population[x])*100))
  inftraj$state = 'Infected'
  inftraj$Day = 1:nrow(inftraj)
  remtraj = as.data.frame(sapply(agegroupings, function(x) rowSums(out[,paste0('R[',x,']')])/sum(population[x])*100))
  remtraj$state = 'Removed'
  remtraj$Day = 1:nrow(inftraj)
  together[[i]] = rbind(inftraj,remtraj)
  together[[i]]$`Contact matrix` = names(compare_matrices)[i]
}

reference = reshape2::melt(do.call(rbind,together), id.vars=c('Day','state','Contact matrix'))


mine <- list()
population = pop17$V1
peak_number_mine = c()
agegroupings = list(`Under 20`=1:4,`Working age`=5:13,`Retirement age`=14:length(population))
for(i in 1:nsamples){
  cm = as.matrix(dcast(contactmatrix[[i]], factor(Who,levels=newagelabels)~factor(Whom,levels=newagelabels), value.var='V1')[,-1])
  
  out = simulate_epi_model(epidemic, population, cm) 
  infected = rowSums(out[,grepl('I',colnames(out))])
  peak_day = which.max(infected)
  peak_number_mine[i] = max(infected)
  
  inftraj = as.data.frame(sapply(agegroupings, function(x) rowSums(out[,paste0('I[',x,']')])/sum(population[x])*100))
  inftraj$state = 'Infected'
  inftraj$Day = 1:nrow(inftraj)
  remtraj = as.data.frame(sapply(agegroupings, function(x) rowSums(out[,paste0('R[',x,']')])/sum(population[x])*100))
  remtraj$state = 'Removed'
  remtraj$Day = 1:nrow(inftraj)
  mine[[i]] = rbind(inftraj,remtraj)
}

joined = setDT(reshape2::melt(do.call(rbind,mine), id.vars=c('Day','state')))
summarised = joined[,c(.(mean=mean(value, na.rm=T)),
          as.list(quantile(value, probs = c(.025, .25, .5, .75, .975), na.rm=T))),by=.(Day, state, variable)]

p1 = ggplot(summarised) +
  geom_line(data=reference, aes(x=Day,y=value,colour=`Contact matrix`,fill=`Contact matrix`),linetype='dashed') +
  geom_line(aes(x=Day,y=mean, colour='Survey data')) +
  geom_ribbon(aes(x=Day, ymin = `2.5%`, ymax = `97.5%`, fill='Survey data'), 
              colour=NA,alpha = 0.15, show.legend=F) +
  geom_ribbon(aes(x=Day, ymin = `25%`, ymax = `75%`, fill='Survey data'), 
              colour=NA,alpha = 0.4, show.legend=F) +
  facet_grid(state~variable,scales='free') +
  labs(y='Percent')  +
  theme_bw(base_size = 14) +
  theme(legend.position = 'top')
ggsave(p1, filename='figures/trajectories.png',width=6.5)

resultstoprint = subset(summarised, state=='Removed'&Day==max(summarised$Day))
tresults = t(resultstoprint[,paste0(round(mean),' (',round(`2.5%`),' to ',round(`97.5%`),')'),by=variable])
reference$value = round(reference$value)
compres = reshape2::dcast(subset(reference, state=='Removed'&Day==max(summarised$Day)), `Contact matrix`~variable)
compres$peak = round(peak_number/1e3)
tresults = cbind(tresults,
                 c('peak',paste0(round(mean(peak_number_mine/1e3)),' (',round(quantile(peak_number_mine/1e3,.025)),' to ',round(quantile(peak_number_mine/1e3,.975)),')')))
{for(i in 1:nrow(tresults)){
  cat(tresults[i,1])
  for(j in 2:ncol(tresults))
    cat(paste0(' & ', tresults[i,j]))
  cat(' \\\\\n')
}
for(i in 1:nrow(compres)){
  cat(compres[i,1])
  for(j in 2:ncol(compres))
    cat(paste0(' & ', compres[i,j]))
  cat(' \\\\\n')
}}


## contact matrices #########################################

allcm = do.call(rbind,contactmatrix)
meancm = allcm[,mean(V1),by=.(Who,Whom)]
(p2 = ggplot(meancm) +
        geom_tile(aes(x=factor(Who,levels=newagelabels),y=factor(Whom,levels=newagelabels),fill=(V1))) +
        # facet_wrap(~locale) +
        scale_fill_viridis_c() +
        labs(x='Who',y='Whom',fill='People') +
        theme_bw(base_size=12) +
        scale_x_discrete(breaks = newagelabels[seq(1,17,by=2)]) +
        scale_y_discrete(breaks = newagelabels[seq(1,17,by=2)]) +
        theme(axis.text.x = element_text(angle = -45, hjust = 0),
              # legend.position = 'top',
              strip.background = element_rect(fill='white'),
              panel.background = element_rect(fill = '#440154'),
              panel.grid = element_blank()))
ggsave(p2, filename='figures/contactmatrix.png')

qvals = c(0.025,0.975)
round(mean(qassortativity),3)
round(quantile(qassortativity, qvals),3)
quantiles = order(qassortativity,decreasing = F)[round(qvals*nsamples)]
for(i in quantiles)
print(ggplot(contactmatrix[[i]]) +
        geom_tile(aes(x=factor(Who,levels=newagelabels),y=factor(Whom,levels=newagelabels),fill=(V1))) +
        # facet_wrap(~locale) +
        scale_fill_viridis_c() +
        labs(x='Who',y='Whom',fill='People',title=i) +
        theme_bw(base_size=8) +
        scale_x_discrete(breaks = newagelabels[seq(1,17,by=2)]) +
        scale_y_discrete(breaks = newagelabels[seq(1,17,by=2)]) +
        theme(axis.text.x = element_text(angle = -45, hjust = 0),
              # legend.position = 'top',
              strip.background = element_rect(fill='white'),
              panel.background = element_rect(fill = '#440154'),
              panel.grid = element_blank()))

library(patchwork)
plot_matrix <- function(mat, title, show_axes = TRUE) {
  mat <- copy(mat)
  mat[, relative := V1 / max(V1)]
  p <- ggplot(mat, aes(
    x = factor(Who, levels = newagelabels),
    y = factor(Whom, levels = newagelabels),
    fill = relative
  )) +
    geom_tile() +
    scale_fill_viridis_c(
      limits = c(0, 1),
      breaks = c(0, 0.5, 1),
      name = "Relative \nintensity"
    ) +
    coord_fixed() +
    labs(x = "Who", y = "Whom") +
    theme_bw(base_size = 14) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid = element_blank()
    ) +
    annotate("text", x = Inf, y = Inf, label = title,
      hjust = 1.05, vjust = 1.5,colour = "white", size = ifelse(title=='Mean',4,3)
    ) 
  if (!show_axes) {
    p <- p + theme(
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks = element_blank()
    )
  }
  p
}

p_mean <- plot_matrix(meancm, "Mean")
p_low  <- plot_matrix(
  contactmatrix[[quantiles[1]]], "2.5% assortativity",
  show_axes = FALSE
)
p_high <- plot_matrix(
  contactmatrix[[quantiles[2]]], "97.5% assortativity",
  show_axes = FALSE
)

small_panels <- (p_low / p_high) &
  theme(plot.margin = margin(0, 0, 0, 0))


(combined <- (p_mean | small_panels) +
  plot_layout(widths = c(2, 1), guides = "collect") &
  theme(legend.position = "right",
        legend.box.spacing = grid::unit(2, "mm"),
        legend.margin = margin(0, 0, 0, 0)))

ggsave("figures/contactmatrix_comparison.png", combined,
       width = 10, height = 7)

## parameter impacts ####################################
result_df = data.frame(`Q index` = qassortativity,
                       `Peak cases` = peak_number_mine/1e3,
                       `Retirement age cases` = subset(joined, Day==366&state=='Removed'&variable=='Retirement age')$value
)

melt1 = reshape2::melt(cbind(location_weight_samples , result_df), variable.name = 'param', id.vars=colnames(result_df), value.name='paramval')
melt2 = reshape2::melt(melt1, id.vars=c('param','paramval'), variable.name = 'result', value.name='resultval')
melt2$result = gsub('\\.',' ',melt2$result)

(scatter = ggplot(melt2, aes(y=paramval, x=resultval)) +
  geom_point(alpha=.25,colour='midnightblue') +
  facet_grid(param~forcats::fct_rev(result),
             labeller = label_wrap_gen(width = 10), 
             scales='free') +
  theme_bw(base_size = 12) +
  theme(strip.background = element_rect(fill='white',colour='white'),
        strip.text.y = element_text(angle=0)) +
  labs(y='Parameter value',x='Outcome value'))

ggsave(scatter,filename='figures/scatter.png',width=6,height=11)
