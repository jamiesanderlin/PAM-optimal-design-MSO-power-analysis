# RMRS 
# Author: Jamie Sanderlin
# Date: 01/29/2026

# cost process

################################# Arguments ####################################
# cost_e:
#       cost for establishing PAM study (includes design, database, supplies, and QA/QC protocols)
# cost_u0:
#       cost per acoustic recorder unit (ARU) at the beginning of the study, including one strap
#       microphone, batteries, and SD cards
# n.units:
#       number of total units (s) available per year
# n.years:
#       number of years for the study
# p.mics:
#       proportion of units expected to have microphone replacements
# p.straps:
#       proportion of units expected to have strap replacements
# p.units:
#       proportion of units expected to be replaced
# cost.increase:
#       yes or no indicating that costs are expected to incur a 1% increase/year
# cost_mic0:
#       cost per microphone at beginning of study
# cost_strap0:
#       cost per strap at beginning of study
# landscapes:
#       matrix of ncells x nlandscapes of vegetation type of landscapes 
#       ('1' indicates mixed conifer and '0' is other)
# sampled:
#       matrix of ncells x nlandscapes x nyears of areas that were sampled
# avg.road.dist:
#       average closest road distance in meters for each landscape
# sd.road.dist:
#       sd closest road distance in meters for each landscape
# n.cells: 
#       Number of cells in each landscape. Whole number.
# n.landscapes:
#       Number of landscapes (for this example number of Ranger districts)
# n.paid:
#       number of paid observers
# n.volunteer:
#       number of volunteer observers
# n.deploy:
#       number of deployments each year
# dutystation.dist:
#       duty station distance to each landscape, vector of size number of landscapes 

################################## Output ######################################

# costdata list saved to global environment. Contains total cost for this rep

################################################################################
logistics.costs <- function(n.paid,n.volunteer,n.FS,EMUsample,dutystation.dist,cost_e,cost_u0,
                            p.mics,p.straps,p.units,cost.increase,cost_mic0,cost_strap0,n.deploy){
  
  #the same hexes are sampled each year for 10 years
  
  #total
  n.samples <- dim(EMUsample)[1]
  
  #assume if there are multiple deployments that the number of samples
  #are split equally between deployments, if unequal put more units in the first deployment
  #to get maximum units per year

  n.units <- ifelse(n.deploy==1,n.samples,ceiling(n.samples/n.deploy))
  
  #################################
  # initial project start-up cost #
  #################################
  
  #note: original equation assumes that there are 4 ARUs per sampling unit
  #CHANGE this if considering 2 per hexagonal unit
  
  cost_0 <- cost_e + cost_u0*2*n.units
  
  #############################################
  # total annual costs (after the first year) #
  #############################################
  #assume years are 10 with this scenario
  n.years <- 10

  #note: if there are no increases in cost for items each year, this 
  #      equation reduces to (n.years-1)*cost per year
  annualcosts <- rep(0,n.years-1)
  
  #change all equations below to reflect either 2 or 4 ARUs/hexagonal unit
  
  for(i in 1:(n.years-1)){
    rep_mics <- p.mics*2*n.units
    rep_straps <- p.straps*2*n.units
    rep_units <- p.units*2*n.units
    
    if(cost.increase=='yes'){
      c_mic = cost_mic0 + cost_mic0*((0.01)^(i))
      c_strap = cost_strap0 + cost_strap0*((0.01)^(i))
      c_u = cost_u0 + cost_u0*((0.01)^(i))
    }
    
    if(cost.increase=='no'){
      c_mic = cost_mic0
      c_strap = cost_strap0
      c_u = cost_u0
    }
    
    annualcosts[i] <- c_mic*rep_mics + c_strap*rep_straps + c_u*rep_units
  }
  
  cost_1 <- sum(annualcosts)
  
  #################################
  # total per sampling unit costs #
  #################################
  #note: if the same units are sampled each year, this reduces to
  #      cost_2*n.units
  #note: using beta estimates and standardization from pilot study to quantify
  #      estimated time. For areas not in the SW or different study systems, 
  #      another linear regression would need to be done.
  
  #__values for time regression__
  mean.min.rd.dist <- 134.008
  sd.min.rd.dist <- 180.763
  beta_0 <- 1.67
  beta_MC <- 0.32
  beta_rd <- 0.34
  
  #standardize distance using same standardization from regression
  EMUsample$road.dist.std <- (EMUsample$road_distance-mean.min.rd.dist)/sd.min.rd.dist
  
  #note that sample dataframes have an indicator for MC so already in right format
  EMUsample$time <- beta_0 + beta_MC*EMUsample$MC + beta_rd * EMUsample$road.dist.std

  totaltime <- sum(EMUsample$time)*10
  
  #assume equal distribution of units across observers with pairs of observers visiting one unit
  total.pairs <- (n.volunteer + n.paid + n.FS)/2
  
  #total time when pairs can simultaneously sample
  totaltime.prs <- totaltime/total.pairs
  
  #determine the wage x observer component
  wage.volunteer <- 6.25*n.volunteer#assume $50/day per diem for participatory scientists, which is equivalent to $6.25/hour
  wage.paid <- 21.5*n.paid           #assume $21.5/hour for paid technician
  wage.FS <- 0*n.FS                  #assume this wage is already paid for by NFS
  
  wage.obs <- wage.volunteer + wage.paid + wage.FS
  
  #note that in our example deployment time and pick up time are the same
  #so the cost equation simplifies to below (separate components are needed
  #if deployment and pick up times differ)

  cost_2 <- 2*totaltime.prs*wage.obs*n.deploy

  ############################
  # total sampling day costs #
  ############################
  
  #drive time from duty station to landscape by landscape
  drive.time <- 2*(dutystation.dist/104.61)
  
  #cost per sampling day from wages and pro-rated vehicle rental/mileage
  cost_vehicle <- 50 #change this value if different pro-rated vehicle rental/mileage
  cost_drive <- cost_vehicle + drive.time*wage.obs
  
  #total sampling days

  #total per day cost, conditional on duty station distance
  
  cost_pd <- 75 #cost per diem for camping with overnight stay
  
  for(i in 1:length(dutystation.dist)){
    if(dutystation.dist < 128.75){
      sample.time1 <- 8-drive.time
    
      totaltime.landscape1 <- totaltime.prs/sample.time1
    
      d1 <- n.deploy*(totaltime.landscape1)
    
      cost_3 <- cost_drive*d1  
    }
    else{
    
      totaltime.landscape2 <- sum(totaltime[,2,])/8
    
      cost_3 <- cost_drive + cost_pd*n.paid*d2
    }
  }
  
  ##############
  # total cost #
  ##############
  cost <- cost_0 + cost_1 + cost_2 + cost_3
  
  costdata <- list("cost"= cost)
  
}