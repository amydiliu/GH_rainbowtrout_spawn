
#April 2026
#Code originally written by Dr. Rosalind Leggatt, edited by Amy Di Liu.
#Input files: CSV data files listed below
#Purpose: analyze statistical significance and differences for length, weight, condition factor (CF), offspring numbers, behaviours (Chase male, chase female, attending, female digging), and estimate offspring survival. Plot figures for visualization.

#1 Prep Rworkspace ----
##Load packages####
library (ggplot2)
library(lme4)
library(dplyr)
library(tidyverse)
library(emmeans)
library(brglm2)
library(patchwork) 

##Load all files####

    data_size <- read.csv("GH_length_size_Leggatt2026.csv") 
    #Table and Figure 1 statistics for length/size. Use for section #2 of code
    
    offspring <- read.csv("GH_offspring_numbers_Leggatt2026.csv") 
    #plot 2 and statistics. Use for section #3 of code
    
    survival <- read.csv("GH_percent_survival_estimates_Leggatt2026.csv") 
    #offspring survival estimates suppl. fig 1. Use for section #4 of code
    
    behaviour <- read.csv("GH_behaviour_Leggatt2026.csv") 
    #stats for figures 3 to 6 - behaviours. Use for section #5 of code.
    
    #Plotting figures in section 6 use the dataset "behaviour" for figures 3-6,
    #and dataset "offspring" for figure 2. Figure Suppl. 1 was created in Excel.

    
    
#2 Size/Length statistics------------------------------------------------------------
  #The following stat/codes are examples for group A, 
  #to repeat for B and C simply change the filter(group=="A") to the other letters

 ##Weight####
    sizeA <- data_size %>% filter(group == "A") #filter dataset
    aovAweight = aov(weight~effect,data = sizeA) 
    summary(aovAweight) 
    TukeyHSD(aovAweight) 
    emmAW <- emmeans(aovAweight, "effect")
    pairs(emmAW, adjust = "tukey")
    pairwise_t_test(sizeA, weight~effect,pool.sd = FALSE) 

  ##Length####
    aovAlength = aov(length~effect,data = sizeA)
    summary(aovAlength) 
    TukeyHSD(aovAlength)
    emmAL <- emmeans(aovAlength, "effect")
    pairs(emmAL, adjust = "tukey")
    pairwise_t_test(sizeA, length~effect,pool.sd = FALSE)

  ##Condition factor####
    aovAcf = aov(CF~effect_sex,data = sizeA)
    summary(aovAcf) 
    TukeyHSD(aovAcf)
    pairwise.t.test(sizeA$CF, sizeA$effect) #double checking
    pairwise_t_test(sizeA, CF~effect,pool.sd = FALSE)
    emmACF <- emmeans(aovAcf, "effect_sex")
    pairs(emmACF, adjust = "tukey")

    
    
    
#3 Number of offspring produced per parental cross (Figure 2) ---------------------------
    
    #Group A
    
    offA_NTxT <- offspring %>% filter(Group == "A", pair == "NTxT") #filter dataset
    #this is an example code for A.i "NTxT" repeat analysis of group A.ii with "NTxW"
    #Repeat for B.i. "NTxT", B.ii. "NTxW", B.iii. "TxW",
    #and C.i. "NTxW", C.ii. "TxW"
    
    NT.T.cross = aov(offsp_num~dam*sire,offA_NTxT)
    summary(NT.T.cross) 
    pairs(emmeans(NT.T.cross, ~ dam:sire), adjust = "tukey") 
    
    

    
#4 Proportion of offspring survival by fecundity of females (Suppl. Figure 1) --------------------------------------------------------------------------------
    
    #Estimating survival % of offspring by fecundity of females 
    surv_A <- survival %>% filter(group == "A",) 
    #filter dataset by groups A and B (not for C, 
    #since there is only one female group, NTN or wild, to compare)
    
    surv_model=glm(cbind(est.alive, est.dead) ~ 
                     effect, data=surv_A, family=binomial, method=brglmFit)
    anova(surv_model)
    emmeans(surv_model,pairwise~effect, adjust="tukey", data=surv_A, type = "response") 
    

    
    
#5 Behaviour statistics (Figures 3-6) -------------------------------------------------
    
  #Filter dataset by changing [treatments == to "A.ii." "B.i." "B.ii." "B.iii." "C.i." "C.ii."]
    
    ##Attending - Figure 3 ####
    attending_3 <- behaviour %>% filter(treatment == "A.i." & action == "Attending") 
    attending_model = aov(record~actor,data = attending_3)
    summary(attending_model) 
    pairs(emmeans(attending_model, ~ actor), adjust = "tukey") 
    
    ##Male chase and bites - Figure 4 ####
    ChM_4 <- behaviour %>% filter(treatment == "A.i." & action == "ChM") 
    ChM_model = aov(record~actor*receiver,data = ChM_4)
    summary(ChM_model)
    pairs(emmeans(ChM_model, ~ actor:receiver), adjust = "tukey") 
    
    ##Female chase and bites - Figure 5 ####
    #No analysis for group C 
    ChF_5 <- behaviour %>% filter(treatment == "A.i." & action == "ChF") 
    ChF_model = aov(record~actor*receiver,data = ChF_5)
    summary(ChF_model) 
    pairs(emmeans(ChF_model, ~ actor:receiver), adjust = "tukey") 

    ##Digs ####
    #No analysis for group C
    Dig_6 <- behaviour %>% filter(treatment == "A.i." & action == "Digging") 
    Dig_model = aov(record~actor,data = Dig_6)
    summary(Dig_model) 
    pairs(emmeans(Dig_model, ~ actor), adjust = "tukey")
    
    
    
    
#6 plotting figures general code####---------------------------------------------------------
    #Each of the Figures 2-6 code are similar to the examples below
    
    
    ##Plot 3A########
    plot3A <- behaviour %>% filter(group == "A" & action == "Attending") #filter dataset
    letters3A <- array(c("","","","","a","b","b","b")) #add in significance text
    
    plot_3A  <- ggplot(plot3A, aes (x=total, y=record)) +
      ggtitle("Standard culture rearing")+
      labs(y = "Attending behaviours (a)/\nmale/5 min", x = NULL) +
      geom_boxplot(outlier.shape = NA, alpha = 0.8, width=0.5,
                   fill=c("sienna3","sienna3", "royalblue4","royalblue4",
                          "sienna3", "sienna3", "khaki", "khaki"))+ 
      facet_wrap(~treatment, scales = "free_x")+ 
      #free_x means remove any variables that are not shared
      scale_y_continuous(limits=c(0,0.7), 
                         breaks = seq(0,0.7, by = 0.1), 
                         expand = c(0,0) #makes 0 start at bottom 0
      ) + 
      geom_jitter(width=0, height=0 , size = 1.5, alpha = 0.7)+
      labs(x = NULL) +
      stat_summary(geom = 'text', label = letters3A[1:8], size = 3, fun = max, vjust = -1.5)+ 
      #add significance text above 
      theme(axis.text.x = element_blank(), 
            plot.title=element_text(hjust = 0.5, size = 12),
            strip.background = element_blank(), #no gray background
            strip.text = element_text(face="bold", size=12), 
            panel.background = element_rect(fill = "white"),
            axis.line.x = element_line(color="black", linewidth = 0.5), #manually add x axis
            axis.line.y = element_line(color="black", linewidth = 0.5) #manually add y axis
      )
    
    ##Plot 3B########
    
    plot3B <- behaviour %>% filter(group == "B" & action == "Attending") 
    letters3B <- array(c("a","a","a","b","a","a","b","b")) 
    
    plot_3B  <- ggplot(plot3B, aes (x=total, y=record)) +
      labs(y = NULL, x = NULL) +
      geom_boxplot(outlier.shape = NA, alpha = 0.8, width=0.5,
                   fill=c("sienna3","sienna3", "royalblue4","royalblue4",
                          "sienna3", "sienna3", "khaki", "khaki", "royalblue4", "royalblue4"
                          , "khaki", "khaki"))+ 
      facet_wrap(~treatment, scales = "free_x")+
      scale_y_continuous(limits=c(0,0.7), 
                         breaks = seq(0,0.7, by = 0.1), 
                         expand = c(0,0)) + 
      geom_jitter(width=0, height=0 , size = 1.5, alpha = 0.7)+
      labs(x = NULL) +
      ggtitle("Simulated nature rearing") +
      stat_summary(geom = 'text', label = letters3B[1:12], size = 3, fun = max, vjust = -1.5)+ 
      theme(axis.text.x = element_blank(), 
            plot.title=element_text(hjust = 0.5, size = 12),
            strip.background = element_blank(), 
            strip.text = element_text(face="bold", size=12), 
            panel.background = element_rect(fill = "white"),
            axis.line.x = element_line(color="black", linewidth = 0.5), 
            axis.line.y = element_line(color="black", linewidth = 0.5)
            )
    
    ##Plot 3C #########################
    
    plot3C <- behaviour %>% filter(group == "C" & action == "Attending") 
    letters3C <- array(c("","","a","b")) 
    
    plot_3C  <- ggplot(plot3C, aes (x=total, y=record)) +
      labs(y = NULL, x = NULL) +
      ggtitle("Male competition")+
      geom_boxplot(outlier.shape = NA, alpha = 0.8, width=0.5,
                   fill=c("sienna3","khaki", "royalblue4", "khaki"))+ 
      facet_wrap(~treatment, scales = "free_x")+ 
      scale_y_continuous(limits=c(0,0.87), 
                         breaks = seq(0,0.8, by = 0.1), 
                         expand = c(0,0)) + 
      geom_jitter(width=0, height=0 , size = 1.5, alpha = 0.7)+
      labs(x = NULL) +
      stat_summary(geom = 'text', label = letters3C[1:4], size = 3, fun = max, vjust = -1)+ 
      theme(axis.text.x = element_blank(),
            plot.title=element_text(hjust = 0.5, size = 12),
            strip.background = element_blank(),
            strip.text = element_text(face="bold", size=12), 
            panel.background = element_rect(fill = "white"),
            axis.line.x = element_line(color="black", linewidth = 0.5), 
            axis.line.y = element_line(color="black", linewidth = 0.5)
            )
    
    ##Combine plots ###############
    
    plot_3A + plot_3B + plot_3C + plot_layout(widths = c(3,4,2), heights = 3)
    ggsave("allplot3.png", width = 9, height = 3, units = "in")
    