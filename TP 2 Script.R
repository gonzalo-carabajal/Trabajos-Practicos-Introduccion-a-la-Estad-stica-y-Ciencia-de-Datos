library(MASS)
library(GGally)
library(collections)

# 1)
# data("Pima.tr")
head(Pima.tr)
help("Pima.tr")

pdf("1.pdf", width = 16, height = 16)
corr <- ggpairs(Pima.tr)
print(corr)
dev.off()


# 2)
datos_type_No <- subset(Pima.tr, type == "No")
datos_type_Yes <- subset(Pima.tr, type == "Yes")

par(mfrow=c(1,1))

colores <- c("red", "green")
labels <- c("No", "Yes")
formitas_pch <- c(6, 2)

min_valor_x <- min(min(datos_type_No$age, datos_type_Yes$age))
max_valor_x <- max(max(datos_type_No$age, datos_type_Yes$age))
min_valor_y <- min(min(datos_type_No$glu, datos_type_Yes$glu))
max_valor_y <- max(max(datos_type_No$glu, datos_type_Yes$glu))
ylim_glu_age <- c(min_valor_y*0.95, max_valor_y*1.05)
pdf("2-glu_age.pdf", width = 8, height = 8)
glu_age_juntos <- plot(datos_type_No$age, datos_type_No$glu, ylim = ylim_glu_age, axes=FALSE, frame.plot=TRUE, pch=6, col="red", xlab="Age", ylab= "Glu")
axis(1, seq(min_valor_x, max_valor_x, 5), labels = TRUE, tick = TRUE)
axis(2, seq(min_valor_y, max_valor_y, 20), labels = TRUE, tick = TRUE)
legend(x=56, y=76, title="Type", legend=labels, col=colores, pch=formitas_pch, cex=0.8)
par(new=TRUE)
plot(datos_type_Yes$age, datos_type_Yes$glu, ylim = ylim_glu_age, axes=FALSE, frame.plot=TRUE, pch=2, col="green", xlab="", ylab="")
print(glu_age_juntos)
dev.off()

glu_separacion <- 125
nrow(subset(subset(Pima.tr, glu > glu_separacion), type == "Yes"))
nrow(subset(subset(Pima.tr, glu > glu_separacion), type == "No"))
nrow(subset(subset(Pima.tr, glu <= glu_separacion), type == "Yes"))
nrow(subset(subset(Pima.tr, glu <= glu_separacion), type == "No"))

edad_separacion <- 34
nrow(subset(subset(Pima.tr, age > edad_separacion), type == "Yes"))
nrow(subset(subset(Pima.tr, age > edad_separacion), type == "No"))
nrow(subset(subset(Pima.tr, age <= edad_separacion), type == "Yes"))
nrow(subset(subset(Pima.tr, age <= edad_separacion), type == "No"))

# 3)
pdf("3-boxplots_glu.pdf", width = 8, height = 10)
graficos_boxplots_glu <- boxplot(Pima.tr$glu ~ Pima.tr$type, main="Boxplots - glu", xlab="Type", ylab="Glu")
axis(2, seq(60, 200, 10), labels = TRUE, tick = TRUE)
print(graficos_boxplots_glu)
dev.off()

pdf("3-boxplots_age.pdf", width = 8, height = 10)
graficos_boxplots_age <- boxplot(Pima.tr$age ~ Pima.tr$type, main="Boxplots - age", xlab="Type", ylab="Age")
axis(2, seq(20, 70, 5), labels = TRUE, tick = TRUE)
print(graficos_boxplots_age)
dev.off()

# 4)
vecinos.k <- function(datos, k, x) {
  modulos_datos_menos_x <- abs(datos - x)
  indices <- (order(modulos_datos_menos_x))[1:k]
  return(indices)
}

# 5)
clasificador.vecinos <- function(datos, etiquetas, k, x0) {
  indices <- vecinos.k(datos, k, x0)
  etiquetas_ordenadas_segun_indices <- etiquetas[indices]

  cantidad_por_etiqueta <- dict() # Esto es para ver qué etiquetas empataron
  max_cant <- 0
  for (e in unique(etiquetas_ordenadas_segun_indices)) {
    cant_para_esta_etiqueta <- sum(etiquetas_ordenadas_segun_indices == e)
    if (cant_para_esta_etiqueta > max_cant){
      max_cant <- cant_para_esta_etiqueta
    }
    cantidad_por_etiqueta$set(e, cant_para_esta_etiqueta)
  }
  
  etiquetas_empatadas <- c()
  for (e in unique(etiquetas_ordenadas_segun_indices)) {
    if (as.numeric(cantidad_por_etiqueta$get(e)) == max_cant) {
      etiquetas_empatadas <- append(etiquetas_empatadas, e)
    } 
  }

  set.seed(x0)
  etiqueta_respuesta <- sample(etiquetas_empatadas, 1)
  
  return(etiqueta_respuesta)
}

# 6)
decision_glu_115_vecinos <- clasificador.vecinos(Pima.tr$glu, Pima.tr$type, 5, 115)
datos_glu_115_algunos_vecinos <- subset(Pima.tr, abs(glu - 115) <= 1) # Se verifica que tiene que dar "No"
decision_glu_150_vecinos <- clasificador.vecinos(Pima.tr$glu, Pima.tr$type, 5, 150)
datos_glu_150_algunos_vecinos <- subset(Pima.tr, abs(glu - 150) <= 1) # Se verifica que tiene que dar "Yes"
decision_glu_180_vecinos <- clasificador.vecinos(Pima.tr$glu, Pima.tr$type, 5, 180)
datos_glu_180_algunos_vecinos <- subset(Pima.tr, abs(glu - 180) <= 4) # Se verifica que tiene que dar "Yes"

# 7)
grilla_ks <- seq(1, 100, by=1)
errores_ks <- rep(0, length(grilla_ks))
for(k in grilla_ks) {
  for (i in 1:nrow(Pima.tr)) {
    tipo_predicho <- clasificador.vecinos(Pima.tr[-i, "glu"], Pima.tr[-i, "type"], k, Pima.tr[i, "glu"])
    if (tipo_predicho != Pima.tr[i, "type"]) {
      errores_ks[k] <- errores_ks[k] + 1
    }
  }
}

k_opt <- grilla_ks[which.min(errores_ks)]
loss_ks <- errores_ks/nrow(Pima.tr)
loss_ks[k_opt]
pdf("7.pdf", width = 6, height = 6)
plot_loss_ks <- plot(grilla_ks, loss_ks, xlab="k", ylab="Loss")
print(plot_loss_ks)
dev.off()

# 8)
clasificador.movil <- function(datos, etiquetas, h, x0) {
  modulos_datos_menos_x <- abs(datos - x0)
  mascara_modulos_que_son_leq_h <- (modulos_datos_menos_x <= h)
  #print(mascara_modulos_que_son_leq_h)
  etiquetas_consideradas <- etiquetas[mascara_modulos_que_son_leq_h]
  if (length(etiquetas_consideradas) == 0){
    set.seed(x0)
    return(sample(etiquetas, 1))
  }
  
  cantidad_por_etiqueta <- dict() # Esto es para ver qué etiquetas empataron
  max_cant <- 0
  for (e in unique(etiquetas_consideradas)) {
    cant_para_esta_etiqueta <- sum(etiquetas_consideradas == e)
    if (cant_para_esta_etiqueta > max_cant){
      max_cant <- cant_para_esta_etiqueta
    }
    cantidad_por_etiqueta$set(e, cant_para_esta_etiqueta)
  }
  
  etiquetas_empatadas <- c()
  for (e in unique(etiquetas_consideradas)) {
    if (as.numeric(cantidad_por_etiqueta$get(e)) == max_cant) {
      etiquetas_empatadas <- append(etiquetas_empatadas, e)
    } 
  }
  
  set.seed(x0)
  etiqueta_respuesta <- sample(etiquetas_empatadas, 1)
    
  return(etiqueta_respuesta)
}

# 9)
h_prueba <- 5
decision_glu_115_promedios_moviles <- clasificador.movil(Pima.tr$glu, Pima.tr$type, h_prueba, 115)
datos_glu_115_h_proporcion_No <- mean(subset(Pima.tr, abs(glu - 115) <= h_prueba)$type == "No") # Se verifica que tiene que dar "No"
decision_glu_150_promedios_moviles <- clasificador.movil(Pima.tr$glu, Pima.tr$type, h_prueba, 150)
datos_glu_150_h_proporcion_Yes <- mean(subset(Pima.tr, abs(glu - 150) <= h_prueba)$type == "Yes") # Se verifica que tiene que dar "Yes"
decision_glu_180_promedios_moviles <- clasificador.movil(Pima.tr$glu, Pima.tr$type, h_prueba, 180)
datos_glu_180_h_proporcion_Yes <- mean(subset(Pima.tr, abs(glu - 180) <= h_prueba)$type == "Yes")  # Se verifica que tiene que dar "Yes"

# 10)
grilla_hs <- 1:(max(Pima.tr$glu) - min(Pima.tr$glu))
errores_hs <- rep(0, length(grilla_hs))
for(h in grilla_hs) {
  for (i in 1:nrow(Pima.tr)) {
    tipo_predicho <- clasificador.movil(Pima.tr[-i, "glu"], Pima.tr[-i, "type"], h, Pima.tr[i, "glu"])
    if (tipo_predicho != Pima.tr[i, "type"]) {
      errores_hs[h] <- errores_hs[h] + 1
    }
  }
}

h_opt <- grilla_hs[which.min(errores_hs)]
loss_hs <- errores_hs/nrow(Pima.tr)
loss_hs[h_opt]
pdf("10.pdf", width = 6, height = 6)
plot_loss_hs <- plot(grilla_hs, loss_hs, xlab="h", ylab="Loss")
print(plot_loss_hs)
dev.off()

# 11)
error_k_opt_test <- 0
for (i in 1:nrow(Pima.te)) {
  tipo_predicho <- clasificador.vecinos(Pima.tr[, "glu"], Pima.tr[, "type"], k_opt, Pima.te[i, "glu"])
  if (tipo_predicho != Pima.te[i, "type"]) {
    error_k_opt_test <- error_k_opt_test + 1
  }
}
error_k_opt_test/nrow(Pima.te)

error_h_opt_test <- 0
for (i in 1:nrow(Pima.te)) {
  tipo_predicho <- clasificador.movil(Pima.tr[, "glu"], Pima.tr[, "type"], h_opt, Pima.te[i, "glu"])
  if (tipo_predicho != Pima.te[i, "type"]) {
    error_h_opt_test <- error_h_opt_test + 1
  }
}
error_h_opt_test/nrow(Pima.te)

datos_Te_type_No <- subset(Pima.te, type == "No")
datos_Te_type_Yes <- subset(Pima.te, type == "Yes")
