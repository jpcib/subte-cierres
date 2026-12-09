# subte-cierres

Análisis de los cierres prolongados de estaciones del subte de Buenos Aires a
partir de los datos públicos de molinetes.

## Las tres preguntas

### 1. ¿Cuándo estuvo cerrada cada estación?

La etapa 1 determina los cierres desde el panel: qué estación deja de
registrar entradas mientras el resto de la línea sigue midiendo.
Tabla de recopilación de prensa como primer contraste.

### 2. ¿A dónde va la gente mientras la estación está cerrada?

La etapa 2 mide cuánto de la demanda perdida reaparece en las estaciones
cercanas y hasta qué distancia llega. A.K.A cuánta gente elije seguir 
tomándose el subte (posiblemente) caminando a la estación siguiente.

### 3. ¿Vuelve la misma cantidad de gente cuando reabre?

La etapa 3 mide la tasa de retorno después de la reapertura y cuánto tarda.

Las etapas 2 y 3 usan el mismo estimador: un cociente de cocientes contra una
banda de control de estaciones a 1500 a 3000 metros, medida en las mismas
fechas. La definición está en `R/estimador.R`.

## Reproducir

Hace falta R con `tidyverse`, `sf`, `data.table`, `janitor`, `jsonlite`, `curl` y
`stringi`. `sf` necesita GEOS, GDAL y PROJ del sistema. La corrida de referencia
usó GEOS 3.12.1, GDAL 3.8.4, PROJ 9.4.0 y tidyverse 2.0.0.
No utilicé versionado de paquetes pero eventualmente lo añadiré.

Las rutas son relativas, así que todo se corre desde la raíz del proyecto.

```
Rscript scripts/01-descargar.R        # baja y descomprime los ZIP de molinetes
Rscript scripts/02-limpieza-v2.R      # panel diario por molinete y por estación
Rscript scripts/03-deteccion.R        # etapa 1: detecta los cierres
Rscript scripts/04-absorcion-v2.R     # etapa 2: absorción
Rscript scripts/05-reapertura-v2.R    # etapa 3: reapertura
```

Opcional, un desglose de las dos primeras semanas de la etapa 3:

```
Rscript scripts/05-reapertura-v2-semanas12.R
```

El 04 y el 05 son independientes entre sí: los dos salen del 03 y se pueden
correr en cualquier orden. El 05 tarda unos minutos, sobre todo por el placebo y
el bootstrap.

### Qué produce cada paso

| Paso | Lee | Escribe |
|---|---|---|
| `01-descargar.R` | API de data.buenosaires.gob.ar | `data/molinetes-20NN/`, `data/estaciones-de-subte.geojson` |
| `02-limpieza-v2.R` | `data/molinetes-20NN/` | `data/processed/molinetes_diario.csv`, `molinete_dia.csv`, `scripts/salidas/fechas.csv`, `encabezados.csv` |
| `03-deteccion.R` | lo anterior + `scripts/salidas/fechas.csv`, `data/manual/`, `data/estaciones-de-subte.geojson` | `data/processed/presencia.csv`, `episodios.csv`, `dias_linea.csv`, `dias_ok.csv` |
| `04-absorcion-v2.R` | `R/setup.R` | `scripts/salidas/04-absorcion-v2.log` |
| `05-reapertura-v2.R` | `R/setup.R` | `scripts/salidas/05-reapertura-v2.log` |

Los dos últimos imprimen en pantalla en vez de escribir archivos de datos. Su
salida redirigida es el resultado, y los logs commiteados en `scripts/salidas/`
son la referencia contra la que se comparan las corridas nuevas.

```
Rscript scripts/05-reapertura-v2.R > scripts/salidas/05-reapertura-v2.log 2>&1
```

## Los archivos

### Código vigente

| Archivo | Qué |
|---|---|
| `R/setup.R` | setup común de las etapas 2 y 3: carga datos, arma distancias y la matriz estación × día, fija las ventanas, trae el estimador |
| `R/estimador.R` | las seis funciones del estimador |
| `scripts/01-descargar.R` | descarga |
| `scripts/02-limpieza-v2.R` | limpieza y panel diario |
| `scripts/03-deteccion.R` | etapa 1 |
| `scripts/04-absorcion-v2.R` | etapa 2 |
| `scripts/05-reapertura-v2.R` | etapa 3 |
| `scripts/05-reapertura-v2-semanas12.R` | desglose de las semanas 1 y 2 |
| `tests/test-estimador.R` | 16 chequeos del estimador contra valores fijados |
| `tests/test-consistencia.R` | el 04 y el 05 tienen que dar lo mismo donde se solapan |
| `data/manual/cierres.csv` | fechas de cierre armadas de prensa, para contraste |
| `data/manual/estaciones_alias.csv` | normalización de nombres de estación |

### Deprecado, se conserva

`scripts/02-limpieza.R`, `scripts/04-absorcion.R` y `scripts/05-reapertura.R`
están marcados como deprecados en sus primeras líneas. No se borran porque las
entradas viejas de la bitácora citan sus secciones por número, y porque los
diagnósticos 1, 3, 4 y 5 del `04` son el expediente del contrafáctico que se
descartó.

El `04` y el `05` viejos usaban un contrafáctico de red (un índice de tendencia
construido con el total diario de todas las líneas) que se rompe cuando a una
línea le faltan días. Los `-v2` lo reemplazan por el control local.

## Las tres compuertas

Van en este orden. La primera es rápida; si falla, las otras no importan.

```
Rscript tests/test-estimador.R
Rscript scripts/05-reapertura-v2.R > /tmp/nuevo.log 2>&1
diff scripts/salidas/05-reapertura-v2.log /tmp/nuevo.log
Rscript tests/test-consistencia.R
```

Con `set.seed(2026)` fijo y el ancho de consola fijado en `R/setup.R`, cualquier
cambio que no altere comportamiento tiene que dejar el `diff` vacío. Una cifra
distinta es un bug hasta que se demuestre lo contrario; si el cambio mueve
cifras a propósito, el log se regenera en su propio commit y el mensaje dice qué
se movió y por qué.

## Qué no está en el repo

`data/` está fuera del control de versiones salvo `data/manual/`, que es lo
armado a mano. Los molinetes se vuelven a bajar con `01-descargar.R`: son unos
300 MB comprimidos, 2023 a 2026.

