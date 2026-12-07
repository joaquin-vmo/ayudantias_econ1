# Econometría Aplicada I - Ayudantía 1
# Joaquín Martínez
# estima los resultados de la ayudantía y guarda las tablas en ../output/tablas

library(haven)
library(fixest)

a_latex <- function(tabla, archivo, alineacion) {
  writeLines(c(paste0("\\begin{tabular}{", alineacion, "}"), "\\toprule",
               paste(paste(names(tabla), collapse = " & "), "\\\\"), "\\midrule",
               apply(tabla, 1, function(x) paste(paste(x, collapse = " & "), "\\\\")),
               "\\bottomrule", "\\end{tabular}"),
             file.path("../output/tablas", archivo))
}

setFixest_etable(digits = 3, digits.stats = 3, se.below = TRUE, depvar = FALSE, float = FALSE,
                 signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.1),
                 style.tex = style.tex("aer"), fitstat = ~ n)
dicc <- c("(Intercept)" = "Constante", n = "Observaciones", tratado = "Tratado", difusion = "Difusión",
          mujer = "Mujer", puntaje_base = "Puntaje base",
          "tratado:mujer" = "Tratado $\\times$ mujer", "difusion:mujer" = "Difusión $\\times$ mujer")


# empírico 1 ------------------------------------------------------------------

e1 <- zap_labels(read_dta("../data/colegios.dta"))

table(e1$nse)
mean(e1$nse)
mean(e1$nse[e1$nse != 999])
sum(is.na(e1$tratado))

e1 <- e1[!is.na(e1$tratado), ]
e1$nse[e1$nse == 999] <- NA

# balance
vars <- c(mujer = "Mujer (=1)", edad = "Edad (años)", nse = "Nivel socioeconómico (1--3)",
          pc = "Computador en el hogar (=1)", educ_madre = "Educación de la madre (años)",
          puntaje_base = "Puntaje base")
balance <- do.call(rbind, lapply(names(vars), function(v) {
  r <- feols(reformulate("tratado", v), e1, cluster = ~colegio)
  data.frame(Variable = vars[v],
             Tratados = sprintf("%.3f", mean(e1[[v]][e1$tratado == 1], na.rm = TRUE)),
             Control = sprintf("%.3f", mean(e1[[v]][e1$tratado == 0], na.rm = TRUE)),
             Diferencia = sprintf("%.3f", coef(r)["tratado"]), "E.e." = sprintf("(%.3f)", se(r)["tratado"]),
             "$p$-valor" = sprintf("%.3f", pvalue(r)["tratado"]), check.names = FALSE)
}))
w <- wald(feols(tratado ~ mujer + edad + nse + pc + educ_madre + puntaje_base, e1, cluster = ~colegio), print = FALSE)
balance[nrow(balance) + 1, ] <- c("Test conjunto ($F$ y $p$-valor)", "", "", sprintf("%.2f", w$stat), "", sprintf("%.3f", w$p))
balance
a_latex(balance, "e1_balance.tex", "lccccc")

# efecto
r1 <- feols(puntaje_final ~ tratado, e1, cluster = ~colegio)
r2 <- feols(puntaje_final ~ tratado + puntaje_base, e1, cluster = ~colegio)
r3 <- feols(puntaje_final ~ tratado + puntaje_base + mujer, e1, cluster = ~colegio)
confint(r2)
etable(r1, r2, r3, dict = dicc, tex = TRUE, file = "../output/tablas/e1_efecto.tex", replace = TRUE)

# mismo coeficiente, tres errores estándar
s <- lapply(list("hetero", ~curso, ~colegio), function(v) summary(r2, vcov = v))
errores <- data.frame(c("Robustos (sin cluster)", "Cluster por curso", "Cluster por colegio"),
                      c("--", length(unique(e1$curso)), length(unique(e1$colegio))),
                      sprintf("%.3f", coef(r2)["tratado"]),
                      sprintf("%.3f", sapply(s, function(x) se(x)["tratado"])),
                      sprintf("%.3f", sapply(s, function(x) pvalue(x)["tratado"])))
names(errores) <- c("Cálculo del error estándar", "N.º clusters", "Coeficiente", "Error estándar", "$p$-valor")
errores
a_latex(errores, "e1_errores.tex", "lcccc")

# brechas en el puntaje base
brecha <- function(a, b) sprintf("%.3f", mean(e1$puntaje_base[a]) - mean(e1$puntaje_base[b]))
brechas <- data.frame(c("Con computador -- sin computador", "NSE alto -- NSE bajo", "Mujeres -- hombres"),
                      c(brecha(e1$pc == 1, e1$pc == 0), brecha(e1$nse %in% 3, e1$nse %in% 1),
                        brecha(e1$mujer == 1, e1$mujer == 0)))
names(brechas) <- c("Brecha en el puntaje base", "Diferencia (DE)")
brechas
a_latex(brechas, "e1_brechas.tex", "lc")


# empírico 2 ------------------------------------------------------------------

e2 <- zap_labels(read_dta("../data/difusion.dta"))
e2$grupo <- factor(e2$grupo, levels = c("Tratado", "Difusión", "Control"))

diseno <- data.frame(Grupo = levels(e2$grupo),
                     Colegios = tapply(e2$colegio, e2$grupo, function(x) length(unique(x))),
                     Cursos = tapply(e2$curso, e2$grupo, function(x) length(unique(x))),
                     Alumnos = as.vector(table(e2$grupo)))
diseno
a_latex(diseno, "e2_diseno.tex", "lccc")

# tratado, difusión y su diferencia
p1 <- feols(puntaje_final ~ tratado + difusion + puntaje_base, e2, cluster = ~colegio)
v <- vcov(p1)
dif    <- coef(p1)["tratado"] - coef(p1)["difusion"]
ee_dif <- sqrt(v["tratado", "tratado"] + v["difusion", "difusion"] - 2 * v["tratado", "difusion"])
ic <- rbind(confint(p1)[c("tratado", "difusion"), ],
            dif + c(-1, 1) * qt(.975, degrees_freedom(p1, "t")) * ee_dif)
comparaciones <- data.frame(c("Tratado vs.\\ control", "Difusión vs.\\ control", "Tratado vs.\\ difusión"),
                            sprintf("%.3f", c(coef(p1)[c("tratado", "difusion")], dif)),
                            sprintf("(%.3f)", c(se(p1)[c("tratado", "difusion")], ee_dif)),
                            sprintf("[%.3f, %.3f]", ic[, 1], ic[, 2]))
names(comparaciones) <- c("Comparación", "Coeficiente", "Error estándar", "IC 95\\%")
comparaciones
a_latex(comparaciones, "e2_comparaciones.tex", "lccc")

# pérdida muestral
base <- tapply(e2$puntaje_base, list(e2$grupo, e2$responde), mean)
respuesta <- data.frame(levels(e2$grupo), as.vector(table(e2$grupo)),
                        sprintf("%.1f", 100 * tapply(e2$responde, e2$grupo, mean)),
                        sprintf("%.3f", base[, "1"]), sprintf("%.3f", base[, "0"]))
names(respuesta) <- c("Grupo", "Alumnos", "Responde (\\%)", "Puntaje base: responde", "Puntaje base: no responde")
respuesta
a_latex(respuesta, "e2_respuesta.tex", "lcccc")

feols(responde ~ tratado + difusion, e2, cluster = ~colegio)

p0 <- feols(puntaje_final ~ tratado + difusion, e2, cluster = ~colegio)
etable(p0, p1, dict = dicc, tex = TRUE, file = "../output/tablas/e2_atricion.tex", replace = TRUE)

# heterogeneidad por sexo
h_muj <- feols(puntaje_final ~ tratado + difusion + puntaje_base, e2[e2$mujer == 1, ], cluster = ~colegio)
h_hom <- feols(puntaje_final ~ tratado + difusion + puntaje_base, e2[e2$mujer == 0, ], cluster = ~colegio)
h_int <- feols(puntaje_final ~ tratado + difusion + mujer + tratado:mujer + difusion:mujer + puntaje_base,
               e2, cluster = ~colegio)
etable(h_muj, h_hom, h_int, dict = dicc, headers = c("Solo mujeres", "Solo hombres", "Todos"),
       tex = TRUE, file = "../output/tablas/e2_sexo.tex", replace = TRUE)

# separador de miles de latex: 2,330 -> 2\,330
for (f in list.files("../output/tablas", full.names = TRUE)) {
  writeLines(gsub("([0-9]),([0-9]{3})", "\\1\\\\,\\2", readLines(f)), f)
}
