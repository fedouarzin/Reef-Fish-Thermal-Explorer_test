#Script 4


#-------------------------------------------------------------------------------
# Briere Model Function
#-------------------------------------------------------------------------------


#This function calculates the base probability of occurrence
# based on temperature, using the Briere model, a type of thermal performance
# curve common in ecology and entomology.
# The po is 0 if the temperature is outside the viable range [T_min, T_max].


# @param Temp A numeric value or vector representing the current temperature(s).
# @param T_min A numeric value for the minimum temperature threshold, below which the po is zero.
# @param T_max A numeric value for the maximum temperature threshold, above which the po is zero.

briere <- function(Temp, T_min, T_max) {
  ifelse(Temp > T_min & Temp < T_max,Temp * (Temp - T_min) * (T_max - Temp)^(1 / 2),0)
}



# Calcule la Température Optimale (Topt) pour le modèle de Briere
#
# Cette fonction calcule la solution analytique pour la température optimale (Topt)
# qui maximise la courbe de performance de Briere.

topt <-function(T_min,T_max,m=2){
  ((m+1)*T_min + 2*m*T_max+sqrt(4*m^2*T_max^2+(m+1)^2*T_min^2-4*m^2*T_min*T_max))/(4*m+2)
}


briere_topt<-function(T_min, T_max){
  topt<-topt(T_min,T_max)
  briere(topt,T_min, T_max)
}

# Calcule la performance thermique normalisée de Briere
#
# Cette fonction calcule la performance thermique de Briere et la normalise
# pour avoir une valeur maximale de 1.
briere_max<-function(Temp, T_min, T_max){
  briere(Temp,T_min, T_max)/briere_topt(T_min, T_max)
}






