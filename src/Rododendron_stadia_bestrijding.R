#----------------------------------------------------------------------------
#-----------CASE STUDY INBO PART ON RHODODENDRON MANAGEMENT ---------
#----------------------------------------------------------------------------
library(ggplot2)
#Calculate the effect of no management on the population size of Rhododendron. 
rododendron_nomanagement<-list()
  for(t in 0:10){
    print(t)
    management <-"geen"
    if(t == 0){  
      adulten_t0<-10
      kiemplanten_t0<-10
      juvenielen_t0 <-10
      totaal<-kiemplanten_t0+juvenielen_t0+adulten_t0
      rododendron_nomanagement[[paste0("year_",t)]]<-data.frame(jaar = t,
                                                                       totaal = totaal,
                                                                       kiemplanten = kiemplanten_t0,
                                                                       juvenielen = juvenielen_t0,
                                                                       adulten = adulten_t0,
                                                                       management = management)
      
    }else{
      index<-paste0("year_", t-1)
      adulten_t0<-rododendron_nomanagement[[index]]$adulten
      kiemplanten_t0<-rododendron_nomanagement[[index]]$kiemplanten
      juvenielen_t0 <-rododendron_nomanagement[[index]]$juvenielen
    
    
    kiemplanten_t1 <- 4.84 * adulten_t0
    juvenielen_t1 <- 0.557 * kiemplanten_t0 + 0.024 * juvenielen_t0 
    adulten_t1 <- 0.00735 * juvenielen_t0 + 0.997 * adulten_t0
    
    totaal<-kiemplanten_t1+juvenielen_t1+adulten_t1  
    rododendron_nomanagement[[paste0("year_",t)]]<-data.frame(jaar = t,
                                                                     totaal = totaal,
                                                                     kiemplanten = kiemplanten_t1,
                                                                     juvenielen = juvenielen_t1,
                                                                     adulten = adulten_t1,
                                                                     management = management)
    
    
    }
  }

no_management<-do.call("rbind", rododendron_nomanagement)


#Calculate the effect of different management scenarios (management of seedlings, juveniles, or adults ) on the population size of Rhododendron. For each management scenario, different management strenghts are tested being 0 (removal of all individuals, i.e., 0 individuals left), 0.2 (removal of 80% of individuals, 20% of individuals left), 0.5 (removal of 50% of individuals) and 0.8 (removal of 20% of individuals, 80% of individuals left)
rododendron_model<-list()
for(management in c("kiemplanten", "adulten", "juvenielen")){
  for(management_intensity in c(0,0.2,0.5, 0.8)){
    for(t in 0:10){
      print(t)
      beheer_adult<-ifelse(management=="adulten", management_intensity, 1)
      beheer_kiem<-ifelse(management=="kiemplanten", management_intensity, 1)
      beheer_juveniel<-ifelse(management=="juvenielen", management_intensity, 1)
      
      if(t == 0){  
        #Define start population
        adulten_t0<-10
        kiemplanten_t0<-10
        juvenielen_t0 <-10
        
        totaal<-kiemplanten_t0+juvenielen_t0+adulten_t0
        rododendron_model[[management]][[paste0("Intensity",management_intensity)]][[paste0("year_",t)]]<-data.frame(jaar = t,
                                                                                                                     totaal = totaal,
                                                                                                                     kiemplanten = kiemplanten_t0,
                                                                                                                     juvenielen = juvenielen_t0,
                                                                                                                     adulten = adulten_t0,
                                                                                                                     management = management,
                                                                                                                     management_intensity = management_intensity)
     
      }else{
        #Add effect of management to number of adults in previous year
        index<-paste0("year_", t-1)
        intensity_index<-paste0("Intensity",management_intensity)
        adulten_t0<-rododendron_model[[management]][[intensity_index]][[index]]$adulten*beheer_adult
        kiemplanten_t0<-rododendron_model[[management]][[intensity_index]][[index]]$kiemplanten*beheer_kiem
        juvenielen_t0 <-rododendron_model[[management]][[intensity_index]][[index]]$juvenielen*beheer_juveniel
      
      
      kiemplanten_t1 <- 4.84 * adulten_t0
      juvenielen_t1 <- 0.557 * kiemplanten_t0 + 0.024 * juvenielen_t0 
      adulten_t1 <- 0.00735 * juvenielen_t0 + 0.997 * adulten_t0
      
      totaal<-kiemplanten_t1+juvenielen_t1+adulten_t1 
      rododendron_model[[management]][[paste0("Intensity",management_intensity)]][[paste0("year_",t)]]<-data.frame(jaar = t,
                                                                                                                   totaal = totaal,
                                                                                                                   kiemplanten = kiemplanten_t1,
                                                                                                                   juvenielen = juvenielen_t1,
                                                                                                                   adulten = adulten_t1,
                                                                                                                   management = management,
                                                                                                                   management_intensity = management_intensity)
      }  
       
    }
  }
}

rhododendron_intensity<-do.call("rbind",do.call("rbind", (do.call("rbind", rododendron_model))))


#Plot the population size in function of management of different stadia. Also plot the effect of no management calculated in the first part of this script.
ggplot() +
  geom_line(data =rhododendron_intensity, size=1, aes(color=management))+
  geom_line(data=no_management, size=1, color="grey", linetype=3 )+
  aes(x = jaar, y = totaal) +
  scale_color_manual(values=c("#f0a144ff","#48a8b3ff","#163f6bff"))+
  facet_grid(~management_intensity)+
labs (x=  "Jaar",
      y= "Totaal aantal planten",
      color="Beheer")  +
  theme_test()
