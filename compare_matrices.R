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


popsizes[agegroup=='(75,80]',newage:='(80,119]']
pop16 = popsizes[,sum(N),by=newage]

premhometotal = apply(prem$home, 1, sum)
premhomeav = sum(premhometotal*pop16$V1)/sum(pop16$V1)
premalltotal = apply(prem$all, 1, sum)
premallav = sum(premalltotal*pop16$V1)/sum(pop16$V1)


squireall = squire::get_mixing_matrix('Mexico')
squirealltotal = apply(squireall,1,sum)
squireallav = sum(squirealltotal*pop16$V1)/sum(pop16$V1)

compare_matrices = list(Conmat=t(conmat$all[,-1]),
                        Prem=prem$all,
                        Squire=squireall)
popcounts = list(conmat=pop17$V1,
                 prem=pop16$V1,
                 squire=pop16$V1)

# Q-index of age assortativity \citep{Iozzi2010}
compareq = sapply(compare_matrices, function(x){
  p = x/rowSums(x)
  (sum(diag(p))-1) / (nrow(x)-1)
  })
comparefrac = c(conhomeav/conallav, premhomeav/premallav)

qassortativity = sapply(contactmatrix, function(mat){
  x = as.matrix(dcast(mat,Who~Whom, value.var='V1')[,-1])
  p = x/rowSums(x)
  (sum(diag(p))-1) / (nrow(x)-1)
})


ggplot() +
  geom_histogram(aes(x=qassortativity)) +
  geom_vline(aes(xintercept = compareq))

ggplot(data.frame(x=hh_fraction,y=qassortativity)) +
  geom_point(aes(x=x,y=y)) +
  theme_bw(base_size = 15) +
  labs(x='Fraction of contacts in home',y='Q-index of age assortativity')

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

together <- list()
for(i in 1:3){
  population = popcounts[[i]]
  out = simulate_epi_model(epidemic, population, compare_matrices[[i]]) 
  infected = rowSums(out[,grepl('I',colnames(out))])
  peak_day = which.max(infected)
  peak_number = max(infected)
  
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

ggplot(reference) +
  geom_line(aes(x=Day,y=value,colour=`Contact matrix`)) +
  facet_grid(variable~state) +
  labs(y='Percent') +
  theme_bw(base_size = 15)



mine <- list()
population = pop17$V1
agegroupings = list(`Under 20`=1:4,`Working age`=5:13,`Retirement age`=14:length(population))
for(i in 1:nsamples){
  cm = as.matrix(dcast(contactmatrix[[i]], Who~Whom, value.var='V1')[,-1])
  
  out = simulate_epi_model(epidemic, population, cm) 
  infected = rowSums(out[,grepl('I',colnames(out))])
  peak_day = which.max(infected)
  peak_number = max(infected)
  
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

ggplot(summarised) +
  geom_line(data=reference, aes(x=Day,y=value,colour=`Contact matrix`),linetype='dashed') +
  geom_line(aes(x=Day,y=mean, colour='Survey data')) +
  geom_ribbon(aes(x=Day, ymin = `2.5%`, ymax = `97.5%`), 
              colour=NA,alpha = 0.15, show.legend=F, fill='midnightblue') +
  geom_ribbon(aes(x=Day, ymin = `25%`, ymax = `75%`), 
              colour=NA,alpha = 0.4, show.legend=F, fill='midnightblue') +
  facet_grid(state~variable,scales='free') +
  labs(y='Percent')  +
  theme_bw(base_size = 15) +
  theme(legend.position = 'top')


