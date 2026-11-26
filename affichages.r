# Function d'affichage dans la console
affichage_cons_1 <- function(pop,n_pop,num_pop,n_gen){
  cat(sprintf( "=============== Population %d : Génération %4d ================\n",num_pop,n_gen),sep="")
  
  cat("‖ Il y a ",
      sprintf("%6.2f",pop[1]*100),"% de ",italic("A"),
      " et ",
      sprintf("%6.2f",pop[2]*100),"% de ",italic("a"),
      ".                        ‖\n",sep="")
  
  n_pop_courant <- fun_representation_pop(fun_freq_geno(pop),n_pop)
  
  cat("‖ Soient ",
      red(sprintf("%5.0f",round(n_pop_courant[1])))," rouges, ",
      magenta(sprintf("%5.0f",round(n_pop_courant[2])))," violets et ",
      blue(sprintf("%5.0f",round(n_pop_courant[3])))," bleus.          ‖",
      "\n",
      sep="")
  
  cat("===============================================================\n")
}

# Function qui prend une matrice la transforme en dataframe de colonne A et a et qui
# plot l'Évolution des fréquences alléliques en fonction des générations
affichage_plot_1 <- function(df,nb_pop){
  data_evo <- as.data.frame(df)
  # AFFICHAGE GRAPHIQUE
  plot(data_evo$A,
       type = "l",
       col="red",
       ylim =c(0,1),
       main= paste("Évolution de la fréquence allélique de A\n en fonction des générations\n pour la population",nb_pop),
       xlab="Générations",
       ylab="Fréquences")
  grid()
  #lines(data_evo$a,col="blue")
  
  legend("top",
         legend=c("F(A)"),#, "F(a)"),
         col=c("red" ,"blue"),
         lty=1)
}


affichage_plot_2 <- function(data_evo_1, data_evo_2, n_final_1, n_final_2) {
  
  # Construction du dataframe
  df <- rbind(
    data.frame(
      Generation = seq_len(nrow(data_evo_1)) - 1,
      Frequence = data_evo_1[, 1],
      Population = "Population 1"
    ),
    data.frame(
      Generation = seq_len(nrow(data_evo_2)) - 1,
      Frequence = data_evo_2[, 1],
      Population = "Population 2"
    )
  )
  
  # Paramètres de simulation
  parametres <- paste0(
    "PARAMÈTRES DE SIMULATION\n",
    "────────────────────────────────────────────────────\n",
    "Population 1 : N₀ = ", n_pop_1,
    " | Nf = ", n_final_1,
    " | f₀(A) = ", fq_1_A,
    " | Fitness (AA, Aa, aa) = ",
    paste(vect_fitness1, collapse = " / "), "\n",
    
    "Population 2 : N₀ = ", n_pop_2,
    " | Nf = ", n_final_2,
    " | f₀(A) = ", fq_2_A,
    " | Fitness (AA, Aa, aa) = ",
    paste(vect_fitness2, collapse = " / "), "\n",
    
    "────────────────────────────────────────────────────\n",
    "Migration : 1 → 2 = ", prob_migra_1_vers_2,
    " | 2 → 1 = ", prob_migra_2_vers_1, "\n",
    
    "Mutation : A → a = ", prob_muta_A_vers_a,
    " | a → A = ", prob_muta_a_vers_A, "\n"
  )
  
  # Création du graphique
  p <- ggplot(df, aes(
    x = Generation,
    y = Frequence,
    color = Population
  )) +
    
    geom_line(linewidth = 1) +
    
    scale_color_manual(
      values = c(
        "Population 1" = "#E74C3C",
        "Population 2" = "#3498DB"
      )
    ) +
    
    # Axe Y en pourcentage
    scale_y_continuous(
      labels = scales::label_percent()
    ) +
    
    # Axe X en années
    scale_x_continuous(
      labels = function(x) 1900 + x,
      breaks = seq(0, max(df$Generation), by = 10)
    ) +
    
    labs(
      title = "Évolution du prénom Louise",
      x = "Année",
      y = "Popularité du prénom Louise",
      color = "Population",
      caption = parametres
    ) +
    
    theme_minimal(base_size = 13) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 16,
        hjust = 0.5
      ),
      plot.subtitle = element_text(
        size = 12,
        hjust = 0.5
      ),
      plot.caption = element_text(
        size = 9,
        color = "grey30",
        hjust = 0.5,
        lineheight = 1.5,
        margin = margin(t = 20)
      ),
      
      plot.caption.position = "plot",
      plot.margin = margin(15, 20, 15, 20),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )
  
  print(p)
}

histo_couleurs_pop <- function(resultats) {
  
  pop1 <- fun_representation_pop(
    fun_freq_geno(resultats$tmp_pop1),
    resultats$n_pop_1
  )
  
  pop2 <- fun_representation_pop(
    fun_freq_geno(resultats$tmp_pop2),
    resultats$n_pop_2
  )
  
  donnees <- rbind(pop1, pop2)
  
  couleurs <- c("red3", "salmon",
                "purple3", "plum",
                "blue3", "skyblue")
  
  # Initialisation du graphique
  bp <- barplot(
    donnees,
    beside = TRUE,
    names.arg = c("AA", "Aa", "aa"),
    col = NA,
    border = NA,
    main = "Répartition des génotypes",
    xlab = "Génotypes",
    ylab = "Effectifs",
    ylim = c(0, resultats$n_pop_1)
  )
  
  # Grille en arrière-plan
  grid(nx = NA, ny = NULL, col = "gray80", lty = 2)
  
  # Dessin des barres devant la grille
  barplot(
    donnees,
    beside = TRUE,
    col = couleurs,
    add = TRUE,
    axes = FALSE,
    axisnames = FALSE
  )
  
  # Textes au-dessus des barres
  text(
    x = bp,
    y = donnees,
    labels = rep(c("Pop 1", "Pop 2"), 3),
    pos = 3,
    cex = 0.8
  )
}