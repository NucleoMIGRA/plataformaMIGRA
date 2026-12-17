# Encuesta Nacional de Empleo (ENE)

## Fuente y cobertura

Los productos ENE de DataMigra utilizan los microdatos anuales 2012-2025 del
[Instituto Nacional de Estadísticas](https://www.ine.gob.cl/estadisticas-por-tema/mercado-laboral/ocupacion-y-desocupacion).
Cada archivo anual debe guardarse como `data/raw/ene/anual/ano-AAAA.csv` y
conservar los nombres de variables originales. Los microdatos no se distribuyen
en este repositorio y deben obtenerse desde la fuente oficial.

El script público requiere R y los paquetes `here`, `dplyr`, `readr`,
`stringr`, `tidyr`, `purrr`, `tibble`, `ggplot2`, `scales`, `survey` (versión
verificada: 4.5), `calidad` (versión verificada: 0.8.2) y, opcionalmente,
`ragg` y `patchwork`. El script comprueba las dependencias necesarias, pero no
las instala ni modifica la biblioteca del usuario.

Las dependencias pueden instalarse explícitamente desde CRAN antes de ejecutar
el pipeline:

```r
install.packages(c(
  "here", "dplyr", "readr", "stringr", "tidyr", "purrr", "tibble",
  "ggplot2", "scales", "survey", "calidad", "ragg", "patchwork"
))
```

## Definiciones

- **Nacionalidad:** chilena cuando el código M49 es 152; extranjera para otros
  códigos válidos. Se excluyen 0, 898, 999 y valores faltantes. Nacionalidad no
  equivale a país de nacimiento. `mig4` se conserva como especificación
  alternativa desde 2020, pero no define las series principales.
- **Población en edad de trabajar (PET):** personas de 15 años o más.
- **Ocupados:** códigos 1 a 3 de `cae_general`.
- **Desocupados:** códigos 4 y 5 de `cae_general`.
- **Fuerza de trabajo:** códigos 1 a 5 de `cae_general`.
- **Tasa de participación laboral:** fuerza de trabajo dividida por PET.
- **Tasa de ocupación:** ocupados divididos por PET.
- **Participación extranjera en el empleo:** ocupados extranjeros divididos por
  el total de ocupados. Este indicador no es una tasa de participación laboral.
- **Formalidad:** ocupados con respuesta válida 1 o 2 en `ocup_form`.
- **Protección social:** trabajadores dependientes ocupados elegibles, con
  respuestas válidas 1 o 2 en las preguntas B7. Los códigos no aplicables,
  desconocidos y faltantes no forman parte del denominador.
- **Actividad económica:** rama ajustada `r_p_rev4cl_caenes`, según
  CAENES/CIIU4.CL. La variable `sector` no se utiliza como rama económica.
- **Ponderación:** todas las estimaciones anuales utilizan `fact_anual`.

## Precisión estadística

La precisión está implementada para 2018 y 2025 con el diseño anual ENE:
estratos, UPM y `fact_anual`. El script produce errores estándar, intervalos de
confianza, coeficientes de variación y clasificación de calidad cuando existe
respaldo metodológico. Los cambios interanuales se mantienen como descriptivos
porque no se supone independencia entre años ni se estima automáticamente la
covarianza temporal.

Las figuras no destacan estimaciones cuya recomendación sea `do not publish`.
La tabla `metadata/ene_precision_public.csv` contiene solo estimaciones aptas
para difusión o sujetas a advertencia.

## Reproducción

Desde la raíz del repositorio:

```r
source("code/ene.R")
run_ene(build = "all", force_rebuild = TRUE)
```

El proceso construye bases armonizadas en `data/interim/ene/` y
`data/final/ene/`, y exporta 30 PNG en `figures/ene/` y sus 30 CSV asociados en
`tables/ene/`. También puede ejecutarse por etapas con `build = "prepare"`,
`"tables"`, `"precision"` o `"figures"`.

Esta versión armoniza nacionalidad durante 2012-2025 y corrige los universos de
las tasas laborales, formalidad y protección social. Por ello, algunas cifras
históricas pueden diferir de versiones anteriores de DataMigra.
