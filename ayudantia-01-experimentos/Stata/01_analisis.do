* Econometría Aplicada I - Ayudantía 1
* Joaquín Martínez
* replica R/01_analisis.R con las mismas bases. correr desde la carpeta Stata

clear all
capture log close
log using "../output/logs/01_analisis_stata.log", replace text


* empírico 1 -------------------------------------------------------------------

use "../data/colegios.dta", clear

tab nse, missing
summarize nse
summarize nse if nse != 999
count if missing(tratado)

drop if missing(tratado)
replace nse = . if nse == 999

* balance
foreach v in mujer edad nse pc educ_madre puntaje_base {
    regress `v' tratado, vce(cluster colegio)
}
regress tratado mujer edad nse pc educ_madre puntaje_base, vce(cluster colegio)
testparm mujer edad nse pc educ_madre puntaje_base

* efecto
regress puntaje_final tratado, vce(cluster colegio)
regress puntaje_final tratado puntaje_base, vce(cluster colegio)
regress puntaje_final tratado puntaje_base mujer, vce(cluster colegio)

* mismo coeficiente, tres errores estándar
regress puntaje_final tratado puntaje_base, vce(robust)
regress puntaje_final tratado puntaje_base, vce(cluster curso)

* brechas en el puntaje base
mean puntaje_base, over(pc)
mean puntaje_base, over(nse)
mean puntaje_base, over(mujer)


* empírico 2 -------------------------------------------------------------------

use "../data/difusion.dta", clear

tab grupo

* tratado, difusión y su diferencia
regress puntaje_final tratado difusion puntaje_base, vce(cluster colegio)
lincom tratado - difusion

* pérdida muestral
tabstat responde, by(grupo)
tabstat puntaje_base if responde == 1, by(grupo)
tabstat puntaje_base if responde == 0, by(grupo)
regress responde tratado difusion, vce(cluster colegio)
regress puntaje_final tratado difusion, vce(cluster colegio)

* heterogeneidad por sexo
regress puntaje_final tratado difusion puntaje_base if mujer == 1, vce(cluster colegio)
regress puntaje_final tratado difusion puntaje_base if mujer == 0, vce(cluster colegio)
regress puntaje_final tratado difusion mujer c.tratado#c.mujer c.difusion#c.mujer puntaje_base, vce(cluster colegio)

log close
