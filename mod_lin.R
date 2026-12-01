# mod_lin.R
# Se replica del modelo de regresión lineal múltiple de Santiago-Mejía et al. (2024)
# Vs = b0 + b1*A + b2*Pe + b3*ITH + b4*ITS

# ---- Paquetes ----
for (p in c("readxl", "ggplot2", "car", "lmtest"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(ggplot2)

# ---- Datos (se descargan desde GitHub) ----
url <- "https://raw.githubusercontent.com/evreydi-orduz/Articulo_regresion/main/datos.xlsx"
archivo <- tempfile(fileext = ".xlsx")
download.file(url, destfile = archivo, mode = "wb")
datos <- as.data.frame(readxl::read_excel(archivo))

names(datos) <- c("Sitio", "A", "P", "EMa", "EMi", "Lc", "Le", "Pc", "Pe",
                  "If", "Rc", "Re", "Tc", "ITH", "IPF", "ITS", "Vs")

# Corrección de dos valores mal transcritos, para no bajar el documento del git hub, se corrigió desde el codigo
datos$Vs[datos$Sitio == 1] <- 975871.95
datos$Vs[datos$Sitio == 2] <- 525326.59

calib <- subset(datos, Sitio <= 17)   # calibración: sitios 1-17
valid <- subset(datos, Sitio >= 18)   # validación: sitios 18-27

# ---- Selección de variables: backward stepwise ----
# Quita una a una la variable que menos aporta (mayor valor p en drop1)
# hasta que todas las restantes sean significativas (p < 0.05)
vars <- c("A", "P", "Le", "Pc", "Pe", "Rc", "Re", "Tc", "ITH", "IPF", "ITS")
repeat {
  m <- lm(reformulate(vars, "Vs"), data = calib)
  p <- drop1(m, test = "F")[-1, "Pr(>F)"]
  if (max(p) < 0.05) break
  vars <- vars[-which.max(p)]
}
cat("Variables retenidas por el stepwise:", vars, "\n")

# ---- Modelo final (el del artículo) ----
modelo <- lm(Vs ~ A + Pe + ITH + ITS, data = calib)
print(summary(modelo))

# ---- Supuestos ----
print(shapiro.test(residuals(modelo)))   # normalidad (p > 0.05 = cumple)
print(lmtest::bptest(modelo))            # homocedasticidad (p > 0.05 = cumple)
print(car::vif(modelo))                  # multicolinealidad (VIF < 5 = cumple)

# ---- Validación con los sitios 18-27 ----
valid$Vs_pred <- predict(modelo, newdata = valid)
validacion <- lm(Vs_pred ~ Vs, data = valid)
print(summary(validacion))
cat("R2 de validación:", round(summary(validacion)$r.squared, 4), "\n")

# ---- Figuras ----
dir.create("figuras", showWarnings = FALSE)

# Figura 3 del artículo: volumen predicho vs. observado
fig3 <- ggplot(valid, aes(Vs, Vs_pred)) +
  geom_smooth(method = "lm", formula = y ~ x, color = "black", fill = "grey70") +
  geom_point(size = 2) +
  labs(x = "Volumen observado (m³)", y = "Volumen predicho (m³)",
       title = paste0("Validación (R² = ", round(summary(validacion)$r.squared, 4), ")")) +
  theme_classic()
ggsave("figuras/fig3_validacion.png", fig3, width = 7, height = 5.5, dpi = 300)

# Diagnóstico de residuos
png("figuras/diagnostico_residuos.png", width = 2000, height = 2000, res = 250)
par(mfrow = c(2, 2)); plot(modelo, which = 1:4)
dev.off()
