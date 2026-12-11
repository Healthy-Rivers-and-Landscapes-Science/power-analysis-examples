
##########################
## Power Analysis performed for HRL monitoring in 2026
## code written by Cyril Michel cyril.michel@noaa.gov

##########################

##########################
##Define functions
##########################


## to make simulated capture history for CJS models that resamples from survival distribution (CIs)
simul.cjs.w.se <-function(phi, phi_ucl, phi_lcl,p,marked, factor_change = 1)
{
  n.occasions<-length(p)+1
  phis <-cbind(phi,phi_lcl,phi_ucl)
  phis[phis >= 0.9999] <- 0.9999
  phis[phis <= 0.0001] <- 0.0001
  
  phi_change <- phi*factor_change
  phi_change[phi_change>1] <- 1
  logit_change <- qlogis(phi_change) - qlogis(phi)
  logit_change[is.na(logit_change)] <- 0
  
  phis_logit <- as.data.frame(qlogis(phis))
  phis_logit$upper <- phis_logit$phi_ucl - phis_logit$phi
  phis_logit$lower <- phis_logit$phi - phis_logit$phi_lcl

  phis_logit$max_CI <- apply(phis_logit[,c(4,5)], 1, max)
  phis_logit$SE <- phis_logit$max_CI/1.96
  
  Phi<-matrix(plogis(rnorm(n = (n.occasions-1)*sum(marked), mean = phis_logit$phi, sd = phis_logit$SE)+ logit_change),n.occasions-1,nrow=sum(marked),byrow=T)
  P<-matrix(p,n.occasions-1,nrow=sum(marked),byrow=T)
  
  #n.occasions<-dim(Phi)[2]+1
  CH<-matrix(0,ncol=n.occasions,nrow=sum(marked))
  #define a vector with marking occasion
  mark.occ<-rep(1:length(marked),marked[1:length(marked)])
  #fill in CH
  for (i in 1:sum(marked))
  {
    CH[i,mark.occ[i]]<-1
    if (mark.occ[i]==n.occasions) next
    for(t in (mark.occ[i]+1):n.occasions)
    {
      #survive?
      sur<-rbinom(1,1,Phi[i,t-1])
      if(sur==0) break #move to next
      #recaptured?
      rp<-rbinom(1,1,P[i,t-1])
      if(rp==1) CH[i,t]<-1
    } #t
  } #i
  return(CH)
}

###function to create capture history character inp strings (only need this for RMark runs)
pasty<-function(x) 
{
  k<-ncol(x)
  n<-nrow(x)
  out<-array(dim=n)
  for (i in 1:n)
  {
    out[i]<-paste(x[i,],collapse="")
  }
  return(out)
}

######################
## Now setup simulations for Power analysis
######################

set.seed(50)
#library(RMark)
library(marked)

## this is the number of capture events, i.e. release + receiver stations. So the # of reaches is n.ocass-1
## here setting this to just 3, one release and a dual gate at the bottom of the reach of interest.
n.occas<-3
## this defines number of fish per release group (i.e., if you have a control and impact release group, each should be this size)
marked<- c(100, 200,300,400,500,600,800,1000,1500,3000)
## this defines the baseline capture probability, here set to 95%
p.input<-rep(0.95,n.occas-1)
## this defines reach specific baseline survival, reach 1 is the reach of interest. We will set reach 2 to 95% since survival is typically high between nearby dual gates
phi.input <- expand.grid(seq(0.05,0.9, by = 0.05), 0.95)
## this defines the expected new survival, reach 1 being the reach of interest again
phi.input2 <- expand.grid(seq(0.10,0.95, by = 0.05), 0.95)

## you can also use specific CIs here is baseline survival has associated error. Fixing these to have no error
lcl.input <- expand.grid(seq(0.05,0.9, by = 0.05), 0.95)
ucl.input <- expand.grid(seq(0.05,0.9, by = 0.05), 0.95)

lcl.input2 <- expand.grid(seq(0.10,0.95, by = 0.05), 0.95)
ucl.input2 <- expand.grid(seq(0.10,0.95, by = 0.05), 0.95)

phi.input <- split(phi.input, seq(nrow(phi.input)))
phi.input <- lapply(phi.input, t)

phi.input2 <- split(phi.input2, seq(nrow(phi.input2)))
phi.input2 <- lapply(phi.input2, t)

lcl.input <- split(lcl.input, seq(nrow(lcl.input)))
lcl.input <- lapply(lcl.input, t)

lcl.input2 <- split(lcl.input2, seq(nrow(lcl.input2)))
lcl.input2 <- lapply(lcl.input2, t)

ucl.input <- split(ucl.input, seq(nrow(ucl.input)))
ucl.input <- lapply(ucl.input, t)

ucl.input2 <- split(ucl.input2, seq(nrow(ucl.input2)))
ucl.input2 <- lapply(ucl.input2, t)

phi.final <- mapply(cbind, phi.input, lcl.input, ucl.input, SIMPLIFY = FALSE)
phi.final2 <- mapply(cbind, phi.input2, lcl.input2, ucl.input, SIMPLIFY = FALSE)

## this defines the number of simulations
num_simuls <- 100

## this defines the possible survival improvements. These are simulated on the real scale, i.e., if baseline surv is 0.1, and surv improvement is 2, then resulting survival will be 0.2
surv_improvement <- seq(1.25,3, by = 0.25) ### NO LONGER BEING USED IN THIS POWER ANALYSIS

## create empty list to paste in results from loop (loop is slow, takes several hours, probably could be vectorized to go faster)
simuls <- list()

for(h in 1:length(phi.final)){
  #for(i in surv_improvement){
  for(i in 1:length(phi.final2)){
    for(j in marked){
      if(phi.final2[[i]][1,1] > phi.final[[h]][1,1]){
        k <- 1
        while (k <= num_simuls){
          print(paste("Baseline surv ",phi.final[[h]][1,1],", w. new surv ",phi.final2[[i]][1,1],", using n=",j,", simul #",k,sep=""))
          CH <-rbind(simul.cjs.w.se(phi=phi.final[[h]][,1], phi_lcl = phi.final[[h]][,2], phi_ucl = phi.final[[h]][,3],p=p.input,marked=j, factor_change = rep(1,n.occas - 1)),
                     simul.cjs.w.se(phi=phi.final2[[i]][,1], phi_lcl = phi.final2[[i]][,2], phi_ucl = phi.final2[[i]][,3],p=p.input,marked=j, factor_change = rep(1,n.occas - 1)))
          CH.RMark<-pasty(CH)
          rmark.data<-data.frame(ch=CH.RMark, release=c(rep(0, j), rep(1, j)))
          
          lfc.process <- suppressMessages(process.data(rmark.data, model="CJS", begin.time=1))
          
          lfc.ddl <- make.design.data(lfc.process)
          
          lfc.ddl$Phi$river <- 0
          lfc.ddl$Phi$river[lfc.ddl$Phi$time==1] <- 1
          
          Phi.t.plus.linear.rflow <- list(formula=~time + river:release)
          Phi.t <- list(formula= ~time)
          p.1 <- list(formula= ~1)
          
          simul <- tryCatch(suppressMessages(crm(lfc.process, lfc.ddl, model.parameters=list(Phi=Phi.t.plus.linear.rflow, p=p.1), hessian = T)), error = function(e) {return(e)})
          if (inherits(simul, "error")) {
            next
          }
          control <- simul$results$reals$Phi[1,5:8]
          colnames(control) <- c("control_phi","control_se","control_lcl","control_ucl")
          impact <- simul$results$reals$Phi[3,5:8]
          colnames(impact) <- c("impact_phi","impact_se","impact_lcl","impact_ucl")
          results <- cbind(control, impact)
          beta_est <- unlist(simul$results$beta)["Phi.river:release"]
          beta_se  <- sqrt(diag(simul$results$beta.vcv))["Phi.river:release"]
          ## remove simulations where beta error is NA or large, these models likely have identifiability issues when a survival rate is too close to 1
          if (is.na(beta_se)){
            next
          }
          if (beta_se > 2){
            next
          }
          results[,c("beta_change","beta_se","beta_change_lcl","beta_change_ucl")] <- cbind(beta_est, beta_se, beta_est - 1.96 * beta_se, beta_est + 1.96 * beta_se)
          simuls[[paste(h,i,j,k,sep = "-")]] <-  cbind(baseline_surv = phi.final[[h]][1,1],new_surv = phi.final2[[i]][1,1],samplesize = j, run_num = k, results)
          
          k <- k+1
          #cleanup(ask=F)
        }
      }
    }
  }
}

## bind together results
final_simul <- do.call(rbind,simuls)

## Are the confidence intervals for the beta coefficient non-overlapping with zero?
final_simul$sig_diff <- final_simul$beta_change_lcl > 0

simul_results <- aggregate(list(signif.models = final_simul$sig_diff), by = list(control_surv_simul = final_simul$baseline_surv, impact_surv_simul = final_simul$new_surv,samplesize = final_simul$samplesize), FUN = sum)
simul_results <- merge(simul_results, aggregate(list(num_simuls = final_simul$sig_diff), by = list(control_surv_simul = final_simul$baseline_surv, impact_surv_simul = final_simul$new_surv,samplesize = final_simul$samplesize), FUN = length))
simul_results <- merge(simul_results, aggregate(list(control_surv_est = final_simul$control_phi), by = list(control_surv_simul = final_simul$baseline_surv, impact_surv_simul = final_simul$new_surv,samplesize = final_simul$samplesize), FUN = mean))
simul_results <- merge(simul_results, aggregate(list(control_surv_est_lci = final_simul$control_phi), by = list(control_surv_simul = final_simul$baseline_surv, impact_surv_simul = final_simul$new_surv,samplesize = final_simul$samplesize), quantile,c(0.025)))
simul_results <- merge(simul_results, aggregate(list(control_surv_est_uci = final_simul$control_phi), by = list(control_surv_simul = final_simul$baseline_surv, impact_surv_simul = final_simul$new_surv,samplesize = final_simul$samplesize), quantile,c(0.975)))
simul_results <- merge(simul_results, aggregate(list(impact_surv_est = final_simul$impact_phi), by = list(control_surv_simul = final_simul$baseline_surv, impact_surv_simul = final_simul$new_surv,samplesize = final_simul$samplesize), FUN = mean))
simul_results <- merge(simul_results, aggregate(list(impact_surv_est_lci = final_simul$impact_phi), by = list(control_surv_simul = final_simul$baseline_surv, impact_surv_simul = final_simul$new_surv,samplesize = final_simul$samplesize), quantile,c(0.025)))
simul_results <- merge(simul_results, aggregate(list(impact_surv_est_uci = final_simul$impact_phi), by = list(control_surv_simul = final_simul$baseline_surv, impact_surv_simul = final_simul$new_surv,samplesize = final_simul$samplesize), quantile,c(0.975)))

## remove simulations that have the same simulated control and impact survival
simul_results <- simul_results[as.character(simul_results$control_surv_simul) != as.character(simul_results$impact_surv_simul),]

write.csv(simul_results,"power_analysis_HRL.csv", row.names = F)

