# Estadisticos descriptivos de los predictores (muestra del modelo final) para el apendice.
source("R/dos_pasos_base.R")
v <- c(educacion = "Education (0-1)", clase_s = "Subjective social class (0-1)", mujer = "Woman",
       interes = "Interest in politics (0-1)", economia = "Economy (0-1)", progreso = "Country progressing (0-1)",
       corrupcion = "Progress against corruption (0-1)", conf_repr = "Trust in representative institutions (0-1)",
       aprueba = "Approves of the president")
t <- data.frame(var = v, mean = sapply(names(v), function(x) mean(d[[x]])), sd = sapply(names(v), function(x) sd(d[[x]])))
f <- rbind(data.frame(var = paste0("Age ", levels(d$edad_g)), mean = as.numeric(prop.table(table(d$edad_g))), sd = NA),
           data.frame(var = paste0("Ideology: ", levels(d$ideo_cat)), mean = as.numeric(prop.table(table(d$ideo_cat))), sd = NA))
out <- rbind(t, f); out$mean <- round(out$mean, 2); out$sd <- round(out$sd, 2)
print(out, row.names = FALSE); write.csv(out, "output/descriptivos.csv", row.names = FALSE)
