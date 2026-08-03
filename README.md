# Implementación de Series de Tiempo Bayesianas - Traspaso de información PSU a PAES

Este repositorio contiene material teórico y práctico desarrollado para la asignatura **Modelos Bayesianos en Machine Learning** de la carrera de Ingeniería Estadística de la Universidad de Santiago de Chile (USACH), correspondiente al período Primavera 2025.

El proyecto aborda el análisis bayesiano de series de tiempo a partir del caso **"El Legado de la PSU: Elicitación de Priors Informativas para la Proyección de la PAES bajo Incertidumbre Estructural"**. Su objetivo es estudiar cómo transferir información histórica desde una serie consolidada, asociada al interés de búsqueda por la PSU, hacia una serie reciente, asociada al interés de búsqueda por la PAES.

El trabajo combina una parte teórica, orientada a explicar modelos autorregresivos, inferencia bayesiana, priors informativas, MCMC, JAGS e intervalos de credibilidad, con una parte práctica implementada en R.

## Informe del proyecto

El informe es el documento central para comprender el problema, la metodología, la implementación y los resultados del proyecto:

[Ver informe completo en PDF](./Informe_MBML_TMR_SF.pdf)

Se recomienda revisarlo antes de ejecutar los scripts, ya que ahí se presenta el contexto de la transición PSU-PAES, la motivación bayesiana del trabajo, la elicitación de priors informativas, la comparación entre modelos y las principales conclusiones.

## Estructura del repositorio

``` text
.
|-- Bases de Datos/
|   |-- PAES.csv
|   `-- PSU.csv
|-- Bibliografía/
|-- Scripts/
|   |-- Algunos Métodos numéricos para aprendizaje/
|   |-- Scripts Ejemplos Profesor/
|   |-- Código Definitivo TMR-SF.R
|   `-- Código Definitivo TMR-SF.txt
|-- .here
|-- Informe_MBML_TMR_SF.pdf
`-- README.md
```

## Contenido principal

- `Bases de Datos/`: contiene los archivos CSV descargados desde Google Trends para los términos PSU y PAES en Chile.
- `Bibliografía/`: libros y material de apoyo sobre series de tiempo, inferencia bayesiana y modelos dinámicos.
- `Scripts/`: códigos en R utilizados para la implementación del proyecto.
- `Scripts/Algunos Métodos numéricos para aprendizaje/`: scripts complementarios de métodos numéricos revisados en el curso.
- `Scripts/Scripts Ejemplos Profesor/`: ejemplos de apoyo asociados a contenidos de modelos bayesianos.
- `Informe_MBML_TMR_SF.pdf`: informe final del proyecto.

## Bibliografía para consulta

La carpeta `Bibliografía/` contiene textos de apoyo que pueden ser demasiado pesados para subirlos directamente a GitHub. Por ello, el repositorio puede mantenerse liviano dejando las referencias necesarias para buscar los libros, artículos o recursos desde sus editoriales, DOI, bibliotecas digitales o gestores bibliográficos.

Referencias principales utilizadas en el informe y material de apoyo:

``` bibtex
@book{pena2001course,
  editor    = {Peña, Daniel and Tiao, George C. and Tsay, Ruey S.},
  title     = {A Course in Time Series Analysis},
  publisher = {John Wiley & Sons},
  year      = {2001}
}

@book{pole1994applied,
  author    = {Pole, Andy and West, Mike and Harrison, Jeff},
  title     = {Applied Bayesian Forecasting and Time Series Analysis},
  publisher = {Springer},
  year      = {1994},
  doi       = {10.1007/978-1-4899-3432-1}
}

@book{prado2010time,
  author    = {Prado, Raquel and West, Mike},
  title     = {Time Series: Modeling, Computation, and Inference},
  publisher = {CRC Press},
  year      = {2010}
}

@book{broemeling2019bayesian,
  author    = {Broemeling, Lyle D.},
  title     = {Bayesian Analysis of Time Series},
  publisher = {Chapman and Hall/CRC},
  year      = {2019}
}

@book{barber2011bayesian,
  editor    = {Barber, David and Cemgil, A. Taylan and Chiappa, Silvia},
  title     = {Bayesian Time Series Models},
  publisher = {Cambridge University Press},
  year      = {2011}
}

@book{ravishanker2022dynamic,
  author    = {Ravishanker, Nalini and Raman, Balaji and Soyer, Refik},
  title     = {Dynamic Time Series Models using R-INLA: An Applied Perspective},
  publisher = {Chapman and Hall/CRC},
  year      = {2022}
}

@article{scott2014predicting,
  author  = {Scott, Steven L. and Varian, Hal R.},
  title   = {Predicting the Present with Bayesian Structural Time Series},
  journal = {International Journal of Mathematical Modelling and Numerical Optimisation},
  volume  = {5},
  number  = {1/2},
  pages   = {4--23},
  year    = {2014},
  doi     = {10.1504/IJMMNO.2014.059942}
}

@article{brodersen2015causalimpact,
  author  = {Brodersen, Kay H. and Gallusser, Fabian and Koehler, Jim and Remy, Nicolas and Scott, Steven L.},
  title   = {Inferring Causal Impact using Bayesian Structural Time-Series Models},
  journal = {The Annals of Applied Statistics},
  volume  = {9},
  number  = {1},
  pages   = {247--274},
  year    = {2015},
  doi     = {10.1214/14-AOAS788}
}
```

También se puede buscar cada fuente directamente por título y autores en Google Scholar, Crossref, WorldCat o en el catálogo de la biblioteca universitaria.

## Script principal

El archivo principal del proyecto es:

[Código Definitivo TMR-SF.R](./Scripts/C%C3%B3digo%20Definitivo%20TMR-SF.R)

Este script desarrolla un flujo secuencial de análisis bayesiano de series de tiempo, incluyendo:

- Carga de librerías y bases de datos mediante rutas relativas con `here`.
- Limpieza y preparación de las series PSU y PAES.
- Estandarización de las series para facilitar la convergencia MCMC.
- Ajuste de un modelo AR(1) bayesiano usando JAGS.
- Elicitación de priors informativas para PAES a partir de la posterior obtenida con la serie PSU.
- Implementación de una aproximación bayesiana tipo ARIMA mediante un modelo AR(3) sobre diferencias.
- Comparación entre modelos bayesianos AR(1), ARIMA bayesiano y enfoques clásicos.
- Cálculo de métricas de desempeño como MAE y RMSE.
- Construcción de intervalos HPD e intervalos de predicción.
- Diagnóstico de convergencia mediante cadenas MCMC y estadístico de Gelman-Rubin.

## Base de datos

Las bases utilizadas corresponden a series mensuales de interés de búsqueda extraídas desde Google Trends para Chile. Los valores están normalizados en una escala de 0 a 100, donde 100 representa el punto de mayor popularidad relativa del término buscado.

Los archivos principales se encuentran en:

``` text
Bases de Datos/PAES.csv
Bases de Datos/PSU.csv
```

La serie PSU se utiliza como fuente histórica para aprender la estructura dinámica del interés por la admisión universitaria. La serie PAES, al ser más reciente, se modela incorporando esa información histórica como prior informativa.

## Metodología

El proyecto utiliza un enfoque bayesiano para enfrentar un problema de escasez de datos históricos. Primero se ajusta un modelo sobre la serie PSU usando priors vagas. Luego, la distribución posterior obtenida se usa para construir priors informativas en el modelamiento de la serie PAES.

La implementación considera modelos autorregresivos estimados mediante MCMC en JAGS. También se compara el enfoque bayesiano con modelos clásicos de series de tiempo implementados con la librería `forecast`.

## Resultados principales

El informe concluye que el enfoque bayesiano permite incorporar información histórica de manera útil para modelar una serie naciente como PAES. En particular, el modelo ARIMA bayesiano aproximado mediante AR(3) obtuvo mejor desempeño que el modelo AR(1), con menor MAE y RMSE.

Los diagnósticos de convergencia reportados muestran valores de Gelman-Rubin cercanos a 1, lo que indica estabilidad de las cadenas MCMC. Además, el modelo bayesiano ARIMA entregó predicciones más coherentes con el contexto histórico de la PAES que algunos enfoques clásicos.

## Reproducibilidad

El proyecto está organizado para ejecutarse desde RStudio usando rutas relativas mediante el paquete `here`. Para ello se incluye un archivo `.here` en la raíz del proyecto, lo que permite que las rutas se resuelvan correctamente sin depender de rutas locales específicas del equipo.

Además de R y RStudio, este proyecto requiere tener instalado **JAGS (Just Another Gibbs Sampler)**, ya que los modelos bayesianos se estiman mediante MCMC usando la librería `rjags`.

JAGS puede descargarse desde:

[https://sourceforge.net/projects/mcmc-jags/](https://sourceforge.net/projects/mcmc-jags/)

Después de instalar JAGS, se recomienda reiniciar RStudio para que R pueda reconocer correctamente la instalación.

Antes de ejecutar el script, se deben instalar las librerías requeridas:

``` r
install.packages("dplyr")
install.packages("lubridate")
install.packages("rjags")
install.packages("coda")
install.packages("forecast")
install.packages("here")
```

Luego, el script puede ejecutarse desde:

``` text
Scripts/Código Definitivo TMR-SF.R
```
