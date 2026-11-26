# On nettoie l'environnement (le global, la console et les graphiques)
rm(list = ls())
cat("\014")
graphics.off()

#install.packages("crayon")
library(crayon)
library(ggplot2)
library(tidyr)


source("config.r")
source("fonctions.r")
source("affichages.r")

#fonction globale responsable de la simulation
main <- function(nb_gen_sim,b_selection,b_migration,b_mutation,b_derive){
  #on affiche les premières générations des pops qui viennent de config.r
  affichage_cons_1(pop1,n_pop_1,1,1)
  tmp_pop1 <- pop1
  affichage_cons_1(pop2,n_pop_2,2,1)
  tmp_pop2 <- pop2
  
  
  #ici on évite un dataframe et rbind car c lent et on met une matrice qu'on convertira pour graphique
  # On crée 2 matrix pour les deux pops et on remplit la première ligne par nos deux pops
  data_evo_1 <- matrix(
    0,
    nrow = nb_gen_sim + 1,
    ncol = 2,
    dimnames = list(NULL, c("A", "a"))
  )
  data_evo_1[1,] <- pop1
  
  data_evo_2 <- matrix(
    0,
    nrow = nb_gen_sim + 1,
    ncol = 2,
    dimnames = list(NULL, c("A", "a"))
  )
  data_evo_2[1,] <- pop2
  
  for(x in 1:nb_gen_sim){
    # On stocke la gen x
    old_pop1 <- tmp_pop1
    old_pop2 <- tmp_pop2
    
    # Selection naturelle 
    if(b_selection){
      tmp_pop1 <- reproduction(old_pop1,vect_fitness1,n_pop_1)
      tmp_pop2 <- reproduction(old_pop2,vect_fitness2,n_pop_2)
    }else{ # Si cest à false ca fait une reproduction avec 1 de fitness partout
      tmp_pop1 <- reproduction(old_pop1,c(1,1,1),n_pop_1)
      tmp_pop2 <- reproduction(old_pop2,c(1,1,1),n_pop_2)
    }
    

    # Migration
    if (b_migration) {
      res_migr <- migration(tmp_pop1,n_pop_1,tmp_pop2,n_pop_2,prob_migra_1_vers_2,prob_migra_2_vers_1)
      tmp_pop1 <- res_migr$pop1
      tmp_pop2 <- res_migr$pop2
      n_pop_1 <- res_migr$n_pop1
      n_pop_2 <- res_migr$n_pop2
    }
    
    if(b_mutation){
      tmp_pop1 <- mutation(tmp_pop1,n_pop_1)
      tmp_pop2 <- mutation(tmp_pop2,n_pop_2)
    }
    
    if(b_derive){
      tmp_pop1 <- derive(tmp_pop1,n_pop_1)
      tmp_pop2 <- derive(tmp_pop2,n_pop_2)
    }
    #On stocke les résultats dans les matrices respectives
    data_evo_1[x+1,] <- tmp_pop1
    data_evo_2[x+1,] <- tmp_pop2
    
    #et on affiche dans la console
    affichage_cons_1(tmp_pop1, n_pop_1, 1,x+1)
    affichage_cons_1(tmp_pop2, n_pop_2, 2,x+1)
    
  }
  # On affiche les graphiques respectifs
  affichage_plot_1(data_evo_1,1)
  affichage_plot_1(data_evo_2,2)
  affichage_plot_2(data_evo_1, data_evo_2,n_pop_1, n_pop_2)
  
  return(
    list(
      tmp_pop1 = tmp_pop1,
      tmp_pop2 = tmp_pop2,
      n_pop_1 = n_pop_1,
      n_pop_2 = n_pop_2
    )
  )
}
# ===============SEEEEEEEEEEEEEDD=====================#
#seed différente
set.seed(as.integer((as.numeric(Sys.time()) %% 1000) * 1e6) %% 14092004)
#même seed
#set.seed(as.integer("10062002"))
# ===============SEEEEEEEEEEEEEDD=====================#


# N_gen, selection, migration, mutation, dérive
resultats <-main(100,TRUE,TRUE,TRUE,TRUE)

pop1 <- resultats$tmp_pop1
pop2 <- resultats$tmp_pop2

n_pop_1 <- resultats$n_pop_1
n_pop_2 <- resultats$n_pop_2

