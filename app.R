#################################################################
# Script 7 : Application Shiny Finale
# Outil interactif pour l'exploration des niches thermiques des poissons récifaux
#
# Fonctionnalités :
# - Vue par espèce avec intervalle de crédibilité à 95%
# - Affichage des paramètres numériques (médiane et IC à 95%)
# - Vue communautaire globale
#################################################################


# --- 1. Préparation ---

# Charger les bibliothèques nécessaires
library(shiny)
library(ggplot2)
library(dplyr)
library(ggtext)

# Charger les fonctions pour la courbe de Briere
tryCatch({
  source("script4_briere_function.R")
}, error = function(e) {
  stop("ERREUR : Fichier 'script4_briere_function.R' introuvable.")
})

# Charger les données enrichies (médianes + quantiles)
tryCatch({
  df_resume_shiny_new <- read.csv("results/shiny/summary_quantiles_parameters.csv")
}, error = function(e) {
  stop("ERREUR : Fichier 'results/shiny/summary_quantiles_parameters.csv' introuvable.")
})

# Charger l'objet graphique de la communauté
tryCatch({
  plot_communautaire <- readRDS("results/shiny/community_plot_object.rds")
}, error = function(e) {
  stop("ERREUR : Fichier 'results/shiny/community_plot_object.rds' introuvable.")
})


# Nettoyer les noms des espèces pour un affichage convivial

df_resume_clean_new <- df_resume_shiny_new %>%
  rename(
    T_min_median = median_T_min_sp,
    T_max_median = median_T_max_sp,
    T_min_low    = low_T_min_sp,
    T_max_low    = low_T_max_sp,
    T_min_high   = high_T_min_sp,
    T_max_high   = high_T_max_sp
  ) %>%
  mutate(
    species_display = gsub("\\.", " ", species),
    species_display = paste0(toupper(substring(species_display, 1, 1)), substring(species_display, 2))
  )











# --- 2. Définition de l'Interface Utilisateur (ui) ---

ui_new <- fluidPage(
  
  # Titre de l'application
  titlePanel("Reef Fish Thermal Niche Explorer"),
  
  sidebarLayout(
    
    sidebarPanel(
      width = 3,
      h4("Selection"),
      selectInput(
        inputId = "species_select",
        label = "Select a species:",
        choices = setNames(df_resume_clean_new$species, df_resume_clean_new$species_display)
      ),
      
      hr(), # Ligne de séparation
      h4("Estimated Median Parameters"),
      p("(95% credible intervals.)"),
      uiOutput("parametres_texte")
    ),
    
    mainPanel(
      width = 9,
      # Système d'onglets pour naviguer entre les vues
      tabsetPanel(
        type = "tabs",
        tabPanel("View by Species", plotOutput("courbe_thermique_plot", height = "650px")),
        tabPanel("Community View", plotOutput("courbe_communautaire_plot", height = "650px"))
      )
    )
  )
)

# --- 3. Définition de la logique du Serveur (server) ---

server_new <- function(input, output) {
  
  # -- Logique pour l'onglet "Vue par Espèce" --
  
  # Objet réactif pour les paramètres de l'espèce choisie
  parametres_reactifs_new <- reactive({
    req(input$species_select) # S'assurer qu'une sélection est faite
    df_resume_clean_new %>%
      filter(species == input$species_select)
  })
  
  # Générer le graphique principal de l'espèce
  output$courbe_thermique_plot <- renderPlot({
    
    parametres <- parametres_reactifs_new()
    
    T_opt_espece <- topt(parametres$T_min_median, parametres$T_max_median)
    
    temp_range <- seq(10, 40, length.out = 301)
    
    curve_df <- data.frame(temp = temp_range) %>%
      mutate(
        prob_median = parametres$b0_median * briere_max(temp_range, parametres$T_min_median, parametres$T_max_median),
        prob_low = parametres$b0_low * briere_max(temp_range, parametres$T_min_high, parametres$T_max_low),
        prob_high = parametres$b0_high * briere_max(temp_range, parametres$T_min_low, parametres$T_max_high)
      )
    
    titre_graphique <- paste0("Thermal performance curve for *", parametres$species_display, "*")
    
    ggplot(curve_df, aes(x = temp)) +
      geom_ribbon(aes(ymin = prob_low, ymax = prob_high), fill = "darkred", alpha = 0.2) +
      geom_line(aes(y = prob_median), color = "darkred", linewidth = 1.5) +
      geom_vline(xintercept = parametres$T_min_median, linetype = "dashed", color = "blue") +
      geom_vline(xintercept = parametres$T_max_median, linetype = "dashed", color = "orange") +
      geom_vline(xintercept = T_opt_espece, linetype = "dashed", color = "purple") +
      geom_hline(yintercept = parametres$b0_median, linetype = "dashed", color = "red") +
      
      
      labs(
        title = titre_graphique,
        subtitle = "The line represents the median response; the shaded area represents the 95% credibility interval.",
        x = "Temperature (°C)",
        y = "Occurrence probability"
      ) +
      coord_cartesian(xlim = c(10, 40), ylim = c(0, 1), expand = FALSE) +
      theme_light(base_size = 16) +
      
      annotate("text", x = parametres$T_min_median, y = 0.95, label = paste("Tmin =", round(parametres$T_min_median, 1)), hjust = 1.1, color = "blue", size = 4.5) +
      annotate("text", x = parametres$T_max_median, y = 0.95, label = paste("Tmax =", round(parametres$T_max_median, 1)), hjust = -0.1, color = "orange", size = 4.5) +
      annotate("text", x = T_opt_espece, y = 0.1, label = paste("Topt =", round(T_opt_espece, 1)), hjust = 1.1, color = "purple", size = 4.5) +
      
      theme(
        plot.title = element_markdown(size = 20),
        plot.subtitle = element_text(size = 12, face = "italic"),
        panel.grid.minor = element_blank()
      )
  })
  
  # Rendre le texte dynamique pour les paramètres
  output$parametres_texte <- renderUI({
    
    parametres <- parametres_reactifs_new()
    T_opt_espece <- topt(parametres$T_min_median, parametres$T_max_median)
    
    HTML(paste(
      sprintf("<b>Tmin:</b> %.2f [%.2f, %.2f] °C<br>", parametres$T_min_median, parametres$T_min_low, parametres$T_min_high),
      sprintf("<b>Tmax:</b> %.2f [%.2f, %.2f] °C<br>", parametres$T_max_median, parametres$T_max_low, parametres$T_max_high),
      sprintf("<b>Topt:</b> %.2f °C<br>", T_opt_espece),
      sprintf("<b>Max. Occurrence (b0):</b> %.2f [%.2f, %.2f]", parametres$b0_median, parametres$b0_low, parametres$b0_high)
    ))
  })
  
  # -- Logique pour l'onglet "Vue Communautaire" --
  
  output$courbe_communautaire_plot <- renderPlot({
    plot_communautaire
  })
  
} # Fin du serveur

# --- 4. Lancer l'application ---

shinyApp(ui_new, server_new)
