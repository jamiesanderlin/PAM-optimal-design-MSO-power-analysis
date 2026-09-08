#author: Jamie Sanderlin
#date: 2/26/2026

#purpose: this script takes results from the MSO power analysis
#         and combines the information with costs to provide some
#         optimal design scenarios

###################
# load functions  #
###################
source(here::here("logistics.sims.load.packages.R"))
source(here::here("logistics.sims.costs.R"))

#################################
# load mso power analysis info  #
#################################

hexdata <- read.csv(here::here('hex_metadata.csv'))
thresholds <- read.csv(here::here('thresholds_long_v2.csv'))

#subset threshold data to only EMUs
emus <- c('BRE', 'BRW', 'CP', 'SRM', 'UGM','hierarchical')

thresholds.subset <- thresholds %>%
  filter(simulation_type %in% emus)

#now only want subset that has a sample size
#will add the 'NA' ones later or just note
#in figure somehow

#different subsets of data based on number of samples that meet
#minimum power thresholds from each EMU and level in power analysis
thresholds.sample <- thresholds.subset %>%
  filter(is.na(sample_size)==FALSE)

#add a column that is an indicator of mixed conifer
mc.types <- c("Southern Rocky Mountain Dry-Mesic Montane Mixed Conifer Forest and Woodland",
             "Rocky Mountain Subalpine Dry-Mesic Spruce-Fir Forest and Woodland",
             "Inter-Mountain Basins Aspen-Mixed Conifer Forest and Woodland",
             "Southern Rocky Mountain Mesic Montane Mixed Conifer Forest and Woodland",
             "Inter-Mountain Basins Subalpine Limber-Bristlecone Pine Woodland",
             "Rocky Mountain Subalpine Mesic-Wet Spruce-Fir Forest and Woodland",
             "Rocky Mountain Lodgepole Pine Forest",
             "Rocky Mountain Subalpine-Montane Limber-Bristlecone Pine Woodland")

hexdata$MC <-0

hexdata <- hexdata %>%
  mutate(MC = replace(MC,veg_type_landfire  %in% mc.types,1))

#################################
# loop through all power levels #
#################################
#####################
# design parameters #
#####################
#levels: types and numbers of observers, sampling unit distribution between landscapes

#only change the number of of observers for each type for each level (6 levels total)
volunteer <- c(rep(10,dim(thresholds.sample)[1]),rep(8,dim(thresholds.sample)[1]),
               rep(4,dim(thresholds.sample)[1]),rep(2,dim(thresholds.sample)[1]),
               rep(0,dim(thresholds.sample)[1]),rep(0,dim(thresholds.sample)[1]))

paid <- c(rep(0,dim(thresholds.sample)[1]),rep(2,dim(thresholds.sample)[1]),
          rep(4,dim(thresholds.sample)[1]),rep(6,dim(thresholds.sample)[1]),
          rep(8,dim(thresholds.sample)[1]),rep(0,dim(thresholds.sample)[1]))

FS <- c(rep(2,dim(thresholds.sample)[1]),rep(2,dim(thresholds.sample)[1]),
               rep(2,dim(thresholds.sample)[1]),rep(2,dim(thresholds.sample)[1]),
               rep(2,dim(thresholds.sample)[1]),rep(10,dim(thresholds.sample)[1]))

thresholds.sample <- rbind(thresholds.sample,thresholds.sample,thresholds.sample,
                           thresholds.sample,thresholds.sample,thresholds.sample)

thresholds.sample$volunteer <- volunteer
thresholds.sample$paid <- paid
thresholds.sample$FS <- FS
thresholds.sample$meancost <- NA
thresholds.sample$sdcost <- NA
thresholds.sample$n.obs.type <- paste(volunteer,'volunteers',paid,'paid',FS,'FS')

#now add levels of number of deployments
n.deploy <- c(rep(1,dim(thresholds.sample)[1]),rep(2,dim(thresholds.sample)[1]),rep(3,dim(thresholds.sample)[1]))

thresholds.sample <- rbind(thresholds.sample,thresholds.sample,thresholds.sample)

thresholds.sample$ndeploy <- n.deploy

totalreps <- 100

for(i in 1:dim(thresholds.sample)[1]){
  
  tempcosts <- rep(NA,totalreps)
  
  #calculate average cost and sd cost over each level with multiple replications of the process
  for(rep in 1:totalreps){

    #given EMU and sample size select a simple random sample to generate
    #areas sampled to obtain road distance and indicator of mixed conifer

    #first allocate 25% of the samples to low occupancy sites based on 2012 Recovery Plan requirement
    n.samples.lowocc <- floor(0.25*thresholds.sample$sample_size[i])
    n.samples.highocc <- thresholds.sample$sample_size[i]-n.samples.lowocc 
  
    if(thresholds.sample$simulation_type[i]!='hierarchical'){
      EMUsubset.low <- hexdata %>%
        filter(emu==thresholds.sample$simulation_type[i] & occupancy=='low')
    
      EMUsubset.high <- hexdata %>%
        filter(emu==thresholds.sample$simulation_type[i] & occupancy=='high')
    
      EMUsample.low <- EMUsubset.low %>% slice_sample(n = n.samples.lowocc)
      EMUsample.high <- EMUsubset.high %>% slice_sample(n = n.samples.highocc)
    
      EMUsample <- rbind(EMUsample.low,EMUsample.high)

    }
  
    if(thresholds.sample$simulation_type[i]=='hierarchical'){
      #equal samples across all EMUS
      #25% of those in each EMU are low occupancy sites
      n.samples.lowocc.emu <- floor(n.samples.lowocc/5)
      n.samples.highocc.emu <- floor(n.samples.highocc/5)
    
      remainder <- thresholds.sample$sample_size[i]-(n.samples.lowocc.emu+n.samples.highocc.emu)*5
    
      n.samples.highocc.emu2 <- rep(n.samples.highocc.emu,5)
    
      emusonly <- c('BRE', 'BRW', 'CP', 'SRM', 'UGM')
    
      #add extra plots to high occupancy sites
      for(k in 1:length(emusonly)){
        if(remainder>0){
          n.samples.highocc.emu2[k] <- 1+n.samples.highocc.emu2[k]
          remainder <- remainder - 1
        }
      }
    
      for(j in 1:length(emusonly)){
        EMUsubset.low <- hexdata %>%
          filter(emu==emusonly[j] & occupancy=='low')
    
        EMUsubset.high <- hexdata %>%
          filter(emu==emusonly[j] & occupancy=='high')
      
        EMUsample.low <- EMUsubset.low %>% slice_sample(n = n.samples.lowocc.emu)
        EMUsample.high <- EMUsubset.high %>% slice_sample(n = n.samples.highocc.emu2[j])
      
        if(j==1){
          EMUsample <- rbind(EMUsample.low,EMUsample.high)}
        else{
          EMUsample <- rbind(EMUsample,EMUsample.low)
          EMUsample <- rbind(EMUsample,EMUsample.high)}
      }
      
    }
    
    #################################
    #    needed for cost estimates   #
    #################################

    #distances loosely based on Kaibab RDs
    dutystation.dist <- 20         #duty station distance (km) to each EMU, assume that local units are responsible for each EMU

    #__use cost/effort estimates from pilot study__
    cost_e <- 10000       #fixed establishment cost (USD)
    cost_u0 <- 430        #cost (USD) per ARU at beginning of study
    p.mics <- 0.124       #proportion of units expected to have microphone replacements
    p.straps <- 0.055     #proportion of units expected to have strap replacement
    p.units <- 0.14       #proportion of units expected to be replaced
    cost.increase <- 'no' #yes or no to indicate there is a cost increase each year
    cost_mic0 <- 25       #cost (USD) per microphone at beginning of study
    cost_strap0 <- 3      #cost (USD) per strap at beginning of study

    #calculate costs
    tempcosts[rep] <- logistics.costs(n.paid=thresholds.sample$paid[i],
                                               n.volunteer=thresholds.sample$volunteer[i],
                                               n.FS=thresholds.sample$FS[i],EMUsample,
                                               dutystation.dist,cost_e,cost_u0,p.mics,p.straps,
                                               p.units,cost.increase,cost_mic0,cost_strap0,
                                               n.deploy=thresholds.sample$ndeploy[i])
  }
  
  thresholds.sample$meancost[i] <- mean(unlist(tempcosts))
  thresholds.sample$sdcost[i] <- sd(unlist(tempcosts))
}

#calculate 95% confidence intervals
thresholds.sample$secost <- thresholds.sample$sd/sqrt(totalreps)

thresholds.sample$costmin <- thresholds.sample$meancost - 1.96*thresholds.sample$secost
thresholds.sample$costmax <- thresholds.sample$meancost + 1.96*thresholds.sample$secost

#export cost file
write.csv(thresholds.sample,"thresholds.sample.costs.2ARUs.csv")

pal <- wes_palette("Zissou1",8,type='continuous')

thresholds.sample$simulation_type <- factor(thresholds.sample$simulation_type, 
                                            levels = c('hierarchical','BRE','BRW','CP','SRM','UGM'))
