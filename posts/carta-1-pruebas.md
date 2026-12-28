# Cuando cierra una estación de subte: las pruebas de cada paso

Este documento acompaña al post. La sección 1 corresponde a la 1 del post, las secciones 2 y 3 a la 2, y la sección 4 a la 3. Para cada paso cuenta qué prueba se hizo antes de creer el resultado y qué dio. Las cifras salen de los scripts del repositorio, corridos sobre el panel de enero de 2022 a septiembre de 2026.

## Los datos

Los registros de molinetes vienen en archivos mensuales, uno por grupo de líneas, con entradas cada quince minutos. Antes de usarlos hubo que resolver varios problemas de origen. Cada línea del archivo viene entre comillas, así que hay que leerla sin respetar comillas. Algunos archivos cambian el orden de las columnas, y por eso se las toma por nombre y nunca por posición. Algunos archivos de 2025 mezclan día/mes y mes/día adentro del mismo archivo; leerlos con un formato solo no da error, pero corre en silencio los días 1 al 12 a otro mes, así que el mes que figura en el nombre del archivo decide cuál de las dos lecturas vale. El encoding también varía de un archivo a otro, y dos archivos de 2022 lo mezclan adentro del mismo archivo, así que Sáenz Peña y Agüero se partían en dos estaciones. El control es contar estaciones: el panel tiene que dar 90, y da 90.

Las entradas son todas las que registra el molinete, pagas y franquiciadas.

## 1. Encontrar los cierres

La primera prueba fue la de los días en que una línea entera no midió. Contar cuántas estaciones reportan no sirve: durante el paro de la línea A del 25 y 26 de marzo de 2023 varias estaciones aparecen igual, con uno a once pasajeros, todos franquiciados. Lo que sí funciona es comparar el volumen del día con la mediana de la línea. Si $P_{l,d}$ son las entradas de la línea $l$ el día $d$, y $M_l$ son las entradas de un día normal de esa línea, la mediana de sus entradas diarias sobre todo el panel, el día $d$ cuenta como caído cuando

$$
M_l = \operatorname{mediana}_{d'} \, P_{l,d'} ,
\qquad
\frac{P_{l,d}}{M_l} < 0{,}05 .
$$

El corte en 5% no cae en un vacío perfecto: entre el 1% y el 10% hay 24 días de línea. Tres quedan por debajo del 5% y cuentan como caídos. Los otros 21 quedan por encima y son todos 1 de enero, 25 de diciembre o el 31 de octubre de 2024. El corte da esta lista: 11 días en la A, 5 en la B, 4 en la C, 63 en la D, 3 en la E y 5 en la H. Los 63 de la D son las elecciones de 2023, dos paros y los 59 días de 2024 en que la línea estuvo cerrada completa.
(Agregar gráfico de logarítmicas)
El orden importa, y se probó. Si se buscan los huecos por estación sin sacar antes esos días, el cierre de la D aparece como dieciséis cierres simultáneos de estación.

Para cada estación $e$ se hace lo mismo, pero solo sobre los días en que su línea operó. $M_e$ es la mediana de las entradas diarias de la estación en esos días, y el día $d$ cuenta como cerrado si

$$
M_e = \operatorname{mediana}_{d'} \, P_{e,d'} ,
\qquad
P_{e,d} < 0{,}05 \cdot M_e .
$$

Los días seguidos así forman un episodio. Antes de fijar el mínimo de siete días se miró la distribución de largos: hay 56 episodios de un solo día, y entre los de siete días o más el más corto dura 17. Con siete días o más quedan 25 episodios.

Cinco terminan exactamente el último día del panel. No son cierres que terminaron sino cierres en curso, y se los separa de entrada. De los veinte terminados, Facultad de Medicina no se puede medir ni durante el cierre ni después, porque los 28 días previos a su cierre caen adentro del cierre de la D y no hay base contra la cual comparar. Quedan 19 eventos para las dos etapas. Medicina solo vuelve a aparecer en la prueba interanual de la sección 2, que usa otra base.

## 2. La comparación

El estimador es un cociente de cocientes. El primero, $Q$, mide cuánto cambió un grupo de estaciones: la suma de sus medias diarias de entradas en la ventana medida $V$, dividida por la suma de sus medias en la base $B$, los 28 días previos al cierre. El grupo puede ser una sola estación, la que cerró, y entonces es $Q_e$, o las vecinas sumadas, $Q_N$. El segundo cociente, $k$, es la misma cuenta hecha sobre el control $C$ en las mismas fechas: las estaciones que están a entre 1500 y 3000 metros. Dividir $Q$ por $k$ deja solo lo que el grupo se movió de más o de menos respecto de su entorno. Para la estación sola, ese cociente es el estimador, $R_e = Q_e / k$. Del control se sacan las estaciones que tuvieron un cierre propio de siete días o más en la base o en la ventana, y también sus vecinas a menos de 1000 metros, porque están absorbiendo gente de ese otro cierre. Las medias se calculan por estación, sobre los días que cada una midió, para que una línea que falta unos días no cambie la cuenta de las otras.

### Las cuentas, paso a paso

Los números de este ejemplo son inventados, solo para mostrar la secuencia. La media de cada estación es su promedio de entradas por día en el período, sobre los días que midió. Sumar las medias de un grupo de estaciones da las entradas de un día promedio del grupo.

Paso 1. Cuánto se movieron las vecinas. Se suman las medias de las vecinas durante el cierre y se divide por la suma de sus medias en los 28 días previos. Ese cociente es $Q_N$.

> Vecinas antes: 20.000 entradas por día. Durante el cierre: 22.000. $Q_N = 22.000 / 20.000 = 1{,}10$: subieron 10%.

Paso 2. Cuánto se movió el control en las mismas fechas. Es la misma cuenta para las estaciones del control, y ese cociente es $k$.

> Control antes: 100.000. Durante: 95.000. $k = 0{,}95$: el control bajó 5%, por la época del año, la tarifa o lo que sea que movió a todo el entorno.

Paso 3. El cociente de cocientes. Se divide el paso 1 por el paso 2, y queda solo lo que las vecinas se movieron de más respecto de su entorno. Restándole 1 da $\Delta_N$, el exceso de las vecinas.

> $1{,}10 / 0{,}95 = 1{,}158$. Las vecinas están 15,8% arriba de lo esperado: $\Delta_N = 0{,}158$.

Paso 4. Pasarlo a entradas de la estación cerrada. Lo que la cerrada habría tenido sin el cierre es su media de los 28 días previos multiplicada por $k$; como durante el cierre registra cero, eso es lo que perdió, y se llama $E_e$. Lo que se esperaba de las vecinas es su media previa por $k$, $E_N$, y lo que tuvieron de más es $X_N$. La absorción $A_e$ es ese exceso sobre lo que perdió la cerrada.

> Cerrada antes: 5.000. $E_e = 5.000 \times 0{,}95 = 4.750$ entradas por día perdidas.
>
> Vecinas: $E_N = 20.000 \times 0{,}95 = 19.000$. Tuvieron 22.000, así que $X_N = 3.000$.
>
> $A_e = 3.000 / 4.750 = 0{,}63$: de cada 100 entradas que perdió la cerrada, 63 aparecen en las vecinas.

El apalancamiento se ve en el mismo ejemplo. Las vecinas son cuatro veces más grandes que la cerrada, $\lambda_e = 4$. Un error de 1% en lo que se espera de ellas son 190 entradas, que en la cerrada son 4 puntos de absorción. Con vecinas 22,6 veces más grandes, como las de Lima, el mismo 1% son casi 23 puntos.

En la etapa 3 los pasos 1 a 3 son los mismos, aplicados a la propia estación una vez que reabrió: su media después de reabrir sobre su media en los 28 días previos es $Q_e$, y dividida por $k$ da $R_e$. En el placebo es igual, con una semana anterior al cierre como ventana. El paso 4 no se usa. Mientras la estación está cerrada su media es cero, $R_e$ da cero y no dice nada.

### Glosario

- $d$: un día del panel.
- $P_{l,d}$, $P_{e,d}$: entradas de la línea $l$ y de la estación $e$ el día $d$.
- $M_l$, $M_e$: entradas de un día normal de la línea y de la estación, la mediana de sus entradas diarias.
- $t_0$, $t_1$: primer y último día del cierre. $D$: días que duró, de calendario. En la correlación de la sección 4 se cuentan solo los días en que la línea operó.
- $B$: la base, los 28 días anteriores al cierre, $[\, t_0 - 28, \; t_0 - 1 \,]$. En el interanual, la ventana posterior corrida 52 o 104 semanas.
- $V$: la ventana medida. Según la prueba, el cierre, una semana del placebo, los 60 días después de reabrir o una semana de la curva.
- $\bar{x}^B_i$, $\bar{x}^V_i$: media diaria de entradas de la estación $i$ en $B$ y en $V$, sobre los días que midió.
- $C$: el control, las estaciones a entre 1500 y 3000 metros, sin las excluidas.
- $N$: las vecinas, las estaciones a menos de 1000 metros, con la misma exclusión que el control.
- $k$: cociente del control. $k_{\text{med}}$: la variante que toma la mediana de los cocientes de cada estación del control.
- $\omega$: peso de la estación más grande del control.
- $Q_e$: cociente de la estación sin corregir, el que se llama crudo.
- $Q_N$: cociente de las vecinas sumadas.
- $R_e$: el estimador para la estación.
- $\Delta_N$: exceso de las vecinas sobre lo esperado.
- $E_e$, $E_N$: entradas diarias esperadas de la estación y de las vecinas.
- $X_N$: entradas diarias de más en las vecinas.
- $A_e$: absorción de un evento. $A$: absorción agregada sobre todos los eventos.
- $H$: déficit agregado de las estaciones reabiertas.
- $\lambda_e$: apalancamiento, cuántas veces más entradas tienen las vecinas de $N$ que la estación.
- $g$: gap, días entre el centro de la base y el centro de la ventana.
- $p_{a,b}$: pendiente de la curva entre las semanas $a$ y $b$. $\delta_1$, $\delta_2$: diferencias entre pendientes.

### La cuenta completa

Las piezas:

$$
k = \frac{\sum_{c \in C} \bar{x}^V_c}{\sum_{c \in C} \bar{x}^B_c},
\qquad
Q_e = \frac{\bar{x}^V_e}{\bar{x}^B_e},
\qquad
Q_N = \frac{\sum_{j \in N} \bar{x}^V_j}{\sum_{j \in N} \bar{x}^B_j}
$$

$$
E_e = k \, \bar{x}^B_e,
\qquad
E_N = k \sum_{j \in N} \bar{x}^B_j,
\qquad
X_N = \sum_{j \in N} \bar{x}^V_j - E_N,
\qquad
\lambda_e = \frac{\sum_{j \in N} \bar{x}^B_j}{\bar{x}^B_e}
$$

Los resultados:

$$
R_e = \frac{Q_e}{k} = \frac{\bar{x}^V_e}{E_e},
\qquad
\Delta_N = \frac{Q_N}{k} - 1,
\qquad
A_e = \frac{X_N}{E_e} = \lambda_e \, \Delta_N
$$

Y las dos cuentas principales escritas enteras, solo con las medias de cada estación:

$$
R_e = \frac{\bar{x}^V_e \,/\, \bar{x}^B_e}{\sum_{c \in C} \bar{x}^V_c \,/\, \sum_{c \in C} \bar{x}^B_c}
$$

$$
A_e = \frac{\sum_{j \in N} \bar{x}^B_j}{\bar{x}^B_e}
\left( \frac{\sum_{j \in N} \bar{x}^V_j \,/\, \sum_{j \in N} \bar{x}^B_j}{\sum_{c \in C} \bar{x}^V_c \,/\, \sum_{c \in C} \bar{x}^B_c} - 1 \right)
$$

$R_e = 1$ quiere decir que la estación se movió igual que su control, y $R_e = 0{,}83$, que hizo el 83% de lo que se esperaba. La igualdad $A_e = \lambda_e \, \Delta_N$ sale de reemplazar las piezas, y dice que la absorción es el exceso de las vecinas multiplicado por el apalancamiento. En el ejemplo, $4 \times 0{,}158 = 0{,}63$. Por eso un error chico en $\Delta_N$ se vuelve grande en $A_e$ cuando $\lambda_e$ es grande.

### Las pruebas del estimador

Antes de este estimador hubo otro, que corregía por la tendencia de toda la red y por un índice estacional de cada línea. Se abandonó por tres pruebas. Un índice estacional por estación no se puede estimar con cuatro años: partiendo los años en dos mitades, los dos perfiles de la misma estación correlacionan 0,69 de mediana, cuando por la forma compartida del año el ruido solo ya daría 0,90. Además, el total de red se rompía cuando faltaba la línea D en 2024, y en un evento eso movía el resultado 16 puntos. Y el contrafáctico de red ponía absorción entre los 1000 y los 1500 metros que el control local no encuentra.

La prueba principal del estimador es un placebo. Se toma la misma base de 28 días y se mide el estimador sobre semanas anteriores al cierre, desde la semana −5 hasta la −52, donde no pasó nada y tiene que dar 1. La ventana de la semana $-w$ es $V = [\, t_0 - 7w, \; t_0 - 7w + 6 \,]$. Se usan solo ventanas sin otros cierres cerca. Los resultados se agrupan según la distancia entre la base y la semana medida, el gap, porque después del cierre esa distancia llega a más de un año:

$$
g = \left| \, \operatorname{centro}(V) - \operatorname{centro}(B) \, \right| .
$$

En el placebo da $g = 7w - 17{,}5$ días. En la semana $w$ después de la reapertura de un cierre de $D$ días da $g = D + 7w + 10{,}5$. En los seis tramos, de 0 a 380 días, la mediana queda entre 0,969 y 1,02, y la banda de cada tramo, remuestreando eventos, incluye el 1. Como medida de ruido se usa la mediana de $|R_e - 1|$ sobre los evento-semana de cada tramo: da entre 4 y 7% con el estimador, contra 11 a 16% con el cociente crudo.

El mismo placebo se hizo con las vecinas, que es el que cita el post. Tendrían que dar 0 y quedan apenas por debajo, entre −1,3 y −2,4% según el tramo.

El placebo también se miró por mes del año. Con el panel que empezaba en 2023, el tramo de 180 a 240 días leía 1,07 y diciembre 1,08, con cinco y siete eventos. Al sumar 2022 entraron los cinco cierres de 2023, y los dos números bajaron a 1,02. Lo que queda es que Carlos Gardel, Uruguay, Scalabrini Ortiz y Río de Janeiro leen alto en sus diciembres de 2023 y 2024, mientras que los diciembres de 2022 de los otros cinco eventos no.

Hay tres pruebas de robustez más. Un segundo control con las estaciones de la misma línea a más de 1500 metros da 0,813 en la ventana de 60 días, contra 0,829 con el control principal, así que la estacionalidad propia de cada línea no mueve el resultado. El control pesa por volumen, y en algunos eventos una sola estación llega a ser el 46% del control; tomando la mediana de los cocientes en lugar del cociente de las sumas, la ventana de 60 días da 0,838. Las dos variantes son

$$
k_{\text{med}} = \operatorname{mediana}_{c \in C} \frac{\bar{x}^V_c}{\bar{x}^B_c},
\qquad
\omega = \frac{\max_{c \in C} \bar{x}^B_c}{\sum_{c \in C} \bar{x}^B_c} ,
$$

y el control de la misma línea es el mismo $k$ calculado sobre otro conjunto $C$. Y la base de 28 días se barrió contra bases de 14, 56 y 84 días. Una base más larga baja el ruido, pero esa comparación todavía no está hecha sobre los mismos eventos, y la base quedó en 28.

El perfil de las semanas previas al cierre muestra que el barrio entero está alrededor de 2% arriba en las semanas que forman la base. Eso hace que la recuperación medida salga 1,5 a 2 puntos baja. No sabemos por qué pasa.

La última prueba es cambiar la base por completo. En lugar de los 28 días previos al cierre, la base pasa a ser los mismos 60 días de la ventana posterior a la reapertura, pero 52 y 104 semanas antes:

$$
B = \bigcup_{a \in A} \left( V - a \right), \qquad A \subseteq \{ 52, 104 \} \text{ semanas} .
$$

Así la época del año es la misma de los dos lados, incluida la estacionalidad propia de cada estación. Un año solo sirve si ni la estación ni ninguna a menos de 1500 metros estuvo cerrada en esa ventana. 17 eventos tienen al menos un año así, y 16 de ellos tienen también la medición principal. Sobre esos 16, las medianas coinciden, 0,818 con la base previa y 0,836 con la interanual, pero evento por evento la correlación es 0,347. Por eso los números de una estación sola tienen 10 a 20 puntos de incertidumbre y el texto habla del conjunto.

## 3. A dónde va la gente mientras la estación está cerrada

En esta etapa la ventana $V$ son los días del cierre y la base $B$ los 28 días anteriores. La cuenta son los pasos 1 a 3 de la sección 2, aplicados a las vecinas. $N$ son las estaciones a menos de 1000 metros de la cerrada, y $C$ el control, las estaciones a entre 1500 y 3000 metros; de los dos grupos se sacan las mismas estaciones excluidas. El exceso de las vecinas es

$$
\Delta_N = \frac{Q_N}{k} - 1
= \frac{\sum_{j \in N} \bar{x}^V_j \,/\, \sum_{j \in N} \bar{x}^B_j}{\sum_{c \in C} \bar{x}^V_c \,/\, \sum_{c \in C} \bar{x}^B_c} - 1 .
$$

Arriba está cuánto cambiaron las vecinas entre la base y el cierre, $Q_N$. Abajo, cuánto cambió el control en las mismas fechas, $k$. Si las vecinas se movieron igual que el control, $\Delta_N = 0$; si se movieron 16% más, $\Delta_N = 0{,}16$.

Durante el cierre, $\Delta_N$ tiene una mediana de 16,4% sobre 18 eventos con vecinas medibles. El que falta de los 19 es Loria: todas sus vecinas quedan afuera por la regla de exclusión que se explica más abajo. En 16 de los 18 el exceso es positivo, y en 14 es de 8,9% o más.

Los otros cuatro son General San Martín, Pasteur, Pueyrredón y Uruguay. Para saber si ahí el cierre no movió a las vecinas o si lo tapaba la época del año, se hizo la misma cuenta con las mismas vecinas y en las mismas fechas de un año limpio. Limpio quiere decir sin cierres a menos de 1500 metros, a más de 60 días del corte de la D y con al menos el 80% de los días medidos. Se toma el año anterior y, si no sirve, dos años antes.

| Cierre | Año de comparación | Con el cierre | Sin el cierre | Diferencia |
|---|---|---|---|---|
| General San Martín | uno antes | −11,2% | −11,7% | +0,6 puntos |
| Pasteur | uno antes | −0,2% | −1,2% | +1,0 puntos |
| Pueyrredón | dos antes | +0,1% | −8,0% | +8,1 puntos |
| Uruguay | ninguno limpio | +2,6% | | |

En General San Martín y en Pasteur las vecinas hacen casi lo mismo con cierre y sin cierre. En Pueyrredón el cero esconde una suba de unos 8 puntos. Uruguay no se puede comparar. Es un chequeo de esos cuatro casos y no corrige la mediana general.

Para saber hasta dónde llega el efecto, la absorción se partió en bandas de distancia y se acumuló por radio, sobre los mismos 11 eventos en todas las bandas para que el acumulado no cambie de muestra. Las bandas de 400 a 700 y de 700 a 1000 metros dan 0,080 y 0,084. Las de 1000 a 1250 y de 1250 a 1500 dan −0,053 y −0,007. A partir del kilómetro no se ve absorción.

La regla de exclusión saca de $N$ y de $C$ a toda estación que, en algún momento de $B$ o de $V$, esté cerrada o quede a menos de 1000 metros de otra estación cerrada. A ese otro cierre lo llamamos cierre ajeno: es el de una estación distinta de la que estamos midiendo. La razón para sacarlas es que esas estaciones pueden estar recibiendo gente del cierre ajeno, y ese exceso no tiene que ver con el nuestro.

Para probar la regla se miró a las estaciones que saca, una por una, con la misma cuenta de las vecinas: su $Q / k - 1$. Si la regla tiene razón, ese exceso tiene que depender de cuándo cae el cierre ajeno respecto de $B$ y $V$:

- Si el cierre ajeno cae solo en $V$, la estación recibe gente de más en la ventana y no en la base, y su exceso tiene que dar positivo.
- Si cae solo en $B$, la estación tenía gente de más en la base que después ya no tiene, y su exceso tiene que dar negativo.
- Si cae en las dos, tiene gente de más en los dos períodos, y el efecto tiende a cancelarse.

Eso es lo que da. Con el cierre ajeno solo en $V$, esas estaciones están 12,0% arriba de lo esperado, y 82% de ellas da positivo. Con el cierre ajeno en las dos, 8,1% arriba, menos que en el caso anterior. Con el cierre ajeno solo en $B$, 2,5% abajo, aunque ese grupo son solo 7 estaciones de un mismo evento. Si $V$ son las dos semanas después de la reapertura, el patrón es más claro: +22,4%, +0,1% y −6,8%. Por eso esas estaciones quedan afuera: su exceso viene del cierre ajeno y no del que estamos midiendo.

La traducción a entradas de la estación cerrada es donde el dato pierde precisión. Por evento, la absorción es el exceso de las vecinas en entradas, dividido por lo que la estación habría tenido, $E_e = k \, \bar{x}^B_e$, con el mismo $k$ del control. Durante el cierre la estación registra cero, así que ese denominador es lo que perdió. Es el paso 4 de la sección 2:

$$
A_e = \frac{\sum_{j \in N} \left( \bar{x}^V_j - k \, \bar{x}^B_j \right)}{E_e} .
$$

El agregado suma entradas sobre los eventos antes de dividir. Son 17: quedan afuera Loria, sin vecinas medibles, y Palermo, sin estaciones medibles entre 1000 y 1500 metros.

$$
A = \frac{\sum_e A_e \, E_e}{\sum_e E_e}
  = \frac{\sum_e \sum_{j \in N_e} \left( \bar{x}^V_j - k_e \, \bar{x}^B_j \right)}{\sum_e k_e \, \bar{x}^B_e} .
$$

Las bandas de distancia son el mismo $A_e$ con $N$ restringido a cada banda, y el acumulado a un radio es la suma de las bandas hasta ese radio. En el agregado, las vecinas recuperan 0,351 de las entradas de la cerrada con la regla de exclusión, y 0,561 si solo se sacan las estaciones cerradas. El primero es un piso, porque en los cierres agrupados la regla deja afuera a las vecinas naturales. El segundo está inflado por vecinas que absorbían de otros cierres. El motivo de la imprecisión es el tamaño relativo. Con

$$
\lambda_e = \frac{\sum_{j \in N} \bar{x}^B_j}{\bar{x}^B_e} ,
$$

un error de 1% en el esperado de las vecinas se vuelve un error de $\lambda_e$ puntos en $A_e$. $\lambda_e$ va de 0,7 en Palermo a 22,6 en Lima, así que un 1% de ruido en las vecinas puede ser casi 23 puntos de la cerrada. Si se cuentan todas las estaciones a menos de 1000 metros, sin la regla de exclusión, el máximo es Piedras, con 24,7. Pero de sus 14 vecinas la cuenta usa solo 6, y con esas $\lambda_e$ es 10,4: el 15,5% de exceso equivale a 1,61 veces las entradas de Piedras. Por evento la cifra va de −1,65 a 2,02, y solo el agregado tiene sentido.

Dos pruebas más sobre esta etapa. La definición vieja, las dos vecinas contiguas de la misma línea, y la nueva, todo lo que está a menos de 1000 metros, dan 0,340 y 0,359 de mediana, con una correlación de 0,925 entre eventos. Y para ver si la absorción cambia con el tiempo se comparó el mes 1 con el mes 3 de cada cierre, sobre el mismo conjunto de vecinas en los dos meses: de 15 eventos, 10 suben y 5 bajan, sin una dirección que se separe del ruido. Sumar los cinco cierres en curso mueve el agregado de 0,351 a 0,367; con ellos el agregado pasa de 17 a 21 eventos, porque uno de los cinco no es medible en esta cuenta.

## 4. Cuánta gente vuelve cuando reabre

La ventana de 60 días empieza el día de la reapertura: si $t_1$ es el último día cerrado, $V = [\, t_1 + 1, \; t_1 + 60 \,]$, y la semana $w$ de la curva es $V = [\, t_1 + 7(w-1) + 1, \; t_1 + 7w \,]$. En las dos se mide $R_e$ contra la misma base de 28 días. Al principio se descartaba la primera semana por precaución, y se probó que no hacía falta: la semana 1 cae sobre la misma trayectoria que las siguientes, sin un salto, y la estación ya mide desde el primer día. La mediana sobre 19 eventos es 0,829, con el cuartil inferior en 0,764 y el superior en 0,913. Con los 9 cierres que no tuvieron otro cierre cerca da 0,766, y con los 10 restantes 0,887. Los cierres cercanos empujan el número para arriba, porque la estación reabierta absorbe gente de la vecina que sigue cerrada.

En entradas, lo que les faltó a las 19 estaciones en esos 60 días suma 1,17 millones. Es el faltante de las estaciones reabiertas, sin descontar lo que pueda estar en las vecinas.

La curva semanal se calculó hasta la semana 24 con los 17 eventos que tienen las 24 semanas completas, para que la forma de la curva no se mueva porque entran o salen eventos. La banda del 90% sale de remuestrear eventos mil veces. En la semana 1 da 0,747 con esos 17 eventos y 0,718 con los 19, que es el rango de 72 a 75% del post. En la semana 12 da 0,890, con banda de 0,853 a 0,942, y desde la semana 21 la banda incluye el 1.

Para la forma de la curva se compararon las pendientes adentro de cada réplica, no las bandas por separado. En cada réplica, $p_{a,b}$ es la pendiente de mínimos cuadrados de la mediana semanal de $R$ sobre las semanas $a$ a $b$, y lo que se mira es la proporción de réplicas en que la diferencia es positiva:

$$
\delta_1 = p_{9,16} - p_{1,8}, \qquad \delta_2 = p_{17,24} - p_{9,16} .
$$

La pendiente de las semanas 9 a 16 es menor que la de las semanas 1 a 8 en el 99% de las réplicas, y eso es firme. Que la curva vuelva a acelerar entre las semanas 17 y 24 pasa en el 89% de las réplicas y no está demostrado. Hubo un intento de medir dónde se aplana la curva, y se descartó: tomaba como asíntota el promedio de las últimas semanas, y al alargar la ventana de 16 a 24 semanas la asíntota y la semana de estabilización se corrían lo mismo que la ventana.

Cada semana de la curva tiene su piso, el valor que da el placebo a esa distancia de la base. Con 2022 ese piso queda entre 0,978 y 1,02 en las 24 semanas, y la curva no necesita corrección.

Las vecinas después de la reapertura se midieron con el mismo control que la estación. Con la red como control parecían soltar todo en la primera semana, pero era un artefacto, porque la red deriva para abajo con el tiempo. Con el control local dan +8,0% en la semana 1 y +6,7% en la semana 2, contra +16,4% durante el cierre, entre +0,7 y +3,5% de la semana 3 a la 11, y entre −3,6 y +2,6% de la 12 a la 24. Su propio placebo da entre −1,3 y −2,4%.

Para ver si la gente que falta en la estación está en las vecinas, se comparó la absorción agregada $A$ de cada semana con el déficit agregado de la estación,

$$
H = \frac{\sum_e \left( E_e - \bar{x}^V_e \right)}{\sum_e E_e} ,
$$

sobre un panel fijo de 14 eventos. El cociente $A / H$ es la parte del hueco que está en las vecinas. En la semana 1 cubren el 11% del hueco y en la semana 2 el 13%, adentro del ruido. Una versión anterior de esta cuenta daba 64% y 89%, pero casi todo era Uruguay, cuyas vecinas estaban absorbiendo de Tribunales, que seguía cerrada.

La relación con el largo del cierre se probó con la correlación de rangos de Spearman entre $D$, los días de cierre, y $R_e$ en la ventana de 60 días. Da 0,05 con el control principal y −0,11 con el de la línea. Con 19 eventos, una correlación tendría que pasar de alrededor de 0,46 para distinguirse de cero.

## Lo que este dato no puede contestar

Los límites de la última sección del post salen de estas mismas pruebas. Dónde está el resto del hueco no se puede decir porque, en entradas, la cuenta de las vecinas queda adentro del ruido del placebo en todas las semanas. Los números por estación tienen el margen que dio el interanual. Y lo que pasa con quienes iban hacia la estación cerrada, o si son menos personas o menos viajes, el molinete no lo registra.

## Reproducibilidad

El análisis sale de cinco scripts que se corren en orden: descarga, limpieza, detección, absorción y reapertura. Dos más hacen las figuras y las cuentas sueltas del post. Las funciones del estimador están en un solo archivo y las usan todos los que miden. Las cifras de absorción y reapertura quedan en logs versionados, y una corrida nueva tiene que dar un diff vacío contra ellos. Hay dos tests: uno compara valores fijados de tres eventos y los casos de la regla de exclusión, y el otro comprueba que la absorción durante el cierre dé lo mismo en el script de absorción y en el de reapertura, que la calculan por separado. Al sumar 2022, el panel de 2023 a 2026 quedó idéntico fila por fila, y dos corridas en directorios separados dieron logs idénticos.
