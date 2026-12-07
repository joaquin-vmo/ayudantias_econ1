# Econometría Aplicada I - Ayudantía 1
# Joaquín Martínez
# simula las bases. efectos verdaderos: colegios.dta 0.25 de; difusion.dta 0.22 de directo y 0.05 de difusión

library(haven)

# empírico 1: 40 colegios (20 tratados), dos cursos por colegio

set.seed(44)

colegios <- data.frame(colegio = 1:40, tratado = sample(rep(0:1, 20)),
                       u_col = rnorm(40, 0, 0.3), v_col = rnorm(40, 0, 0.15))
cursos <- data.frame(colegio = rep(1:40, each = 2), curso = 1:80,
                     u_cur = rnorm(80, 0, 0.15), n = sample(25:35, 80, replace = TRUE))

e1 <- merge(cursos[rep(1:80, cursos$n), ], colegios, by = "colegio")
n1 <- nrow(e1)

e1$mujer      <- rbinom(n1, 1, 0.5)
e1$nse        <- sample(1:3, n1, replace = TRUE, prob = c(.35, .45, .2))
e1$pc         <- rbinom(n1, 1, 0.15 + 0.15 * (e1$nse - 1))
e1$edad       <- sample(14:16, n1, replace = TRUE, prob = c(.3, .5, .2))
e1$educ_madre <- pmin(17, pmax(0, round(rnorm(n1, 9 + 1.5 * e1$nse, 2.5))))

habilidad <- e1$u_col + e1$u_cur + 0.15 * (e1$nse - 2) + 0.2 * e1$pc + rnorm(n1, 0, 0.7)
e1$puntaje_base  <- habilidad + rnorm(n1, 0, 0.6)
e1$puntaje_final <- 0.25 * e1$tratado + habilidad + e1$v_col + 0.05 * e1$mujer + rnorm(n1, 0, 0.6)

# ambos puntajes en de de la línea de base
m <- mean(e1$puntaje_base)
s <- sd(e1$puntaje_base)
e1[c("puntaje_base", "puntaje_final")] <- (e1[c("puntaje_base", "puntaje_final")] - m) / s

# problemas de datos a propósito: código 999 y alumnos sin asignación
e1$nse[sample(n1, round(0.08 * n1))] <- 999
nuevos <- e1[sample(n1, 30), ]
nuevos[c("colegio", "curso", "tratado", "puntaje_base")] <- NA
e1 <- rbind(e1, nuevos)

e1 <- e1[c("colegio", "curso", "tratado", "mujer", "edad", "nse", "pc", "educ_madre", "puntaje_base", "puntaje_final")]
e1$nse <- labelled(e1$nse, c("No responde" = 999))
attr(e1$nse, "label")           <- "Nivel socioeconómico (1 bajo, 2 medio, 3 alto)"
attr(e1$tratado, "label")       <- "1 = colegio asignado a tutorías"
attr(e1$pc, "label")            <- "1 = tiene computador en el hogar"
attr(e1$educ_madre, "label")    <- "Años de educación de la madre"
attr(e1$puntaje_base, "label")  <- "Puntaje matemáticas línea de base (estandarizado)"
attr(e1$puntaje_final, "label") <- "Puntaje matemáticas fin de año (estandarizado con la línea de base)"
write_dta(e1, "../data/colegios.dta")

# empírico 2: 45 colegios (30 tratados); en cada tratado se sortea un curso tratado y uno de difusión

set.seed(1174)

colegios <- data.frame(colegio = 1:45, trat_col = c(rep(1, 30), rep(0, 15))[sample(45)],
                       u_col = rnorm(45, 0, 0.3), v_col = rnorm(45, 0, 0.15))
cursos <- data.frame(colegio = rep(1:45, each = 2), curso = 1:90,
                     u_cur = rnorm(90, 0, 0.15), n = sample(25:35, 90, replace = TRUE))
cursos <- merge(cursos, colegios, by = "colegio")

sorteo <- ave(runif(90), cursos$colegio, FUN = function(x) as.integer(x == max(x)))
cursos$grupo <- ifelse(cursos$trat_col == 0, "Control", ifelse(sorteo == 1, "Tratado", "Difusión"))

e2 <- cursos[rep(1:90, cursos$n), ]
n2 <- nrow(e2)

e2$tratado     <- as.integer(e2$grupo == "Tratado")
e2$difusion    <- as.integer(e2$grupo == "Difusión")
e2$mujer       <- rbinom(n2, 1, 0.5)
e2$amigo_curso <- rbinom(n2, 1, 0.6)

motivacion <- rnorm(n2)
habilidad  <- e2$u_col + e2$u_cur + rnorm(n2, 0, 0.75)
e2$puntaje_base  <- habilidad + rnorm(n2, 0, 0.6)
e2$puntaje_final <- 0.22 * e2$tratado + 0.05 * e2$difusion + habilidad + e2$v_col +
                    0.25 * motivacion + rnorm(n2, 0, 0.55)

m <- mean(e2$puntaje_base)
s <- sd(e2$puntaje_base)
e2[c("puntaje_base", "puntaje_final")] <- (e2[c("puntaje_base", "puntaje_final")] - m) / s

# fuera de los tratados responden menos los de bajo puntaje base
p_resp <- ifelse(e2$tratado == 1, plogis(1.45 + 0.2 * e2$puntaje_base), plogis(1.6 + 0.9 * e2$puntaje_base))
e2$responde <- rbinom(n2, 1, p_resp)
e2$puntaje_final[e2$responde == 0] <- NA

e2 <- e2[c("colegio", "curso", "grupo", "tratado", "difusion", "mujer", "amigo_curso",
           "puntaje_base", "responde", "puntaje_final")]
attr(e2$amigo_curso, "label") <- "1 = mejor amigo en el mismo curso (línea de base)"
attr(e2$responde, "label")    <- "1 = respondió la encuesta final"
write_dta(e2, "../data/difusion.dta")
