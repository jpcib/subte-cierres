
Salís de tu casa para caminar las cuadras que te separan del subte, mientras prendés los auriculares, tratás de recordar si cerraste bien la puerta con llave y si la billetera está en el mismo bolsillo de la cartera que ayer, ya comenzaste a bajar las escaleras del subte. El cartel rojo cae como ascensor sin cables: hoy comenzaban las obras en la estación y cierra durante un mes (si se dignan a cumplir con el plazo).
 Tus planes de todos los días, ~cómo te levantas a la mañana y como volvés a la tarde~ acaban de cambiar. Muy probablemente para mal. Respirás y pensás tus opciones: ¿a cuánto está la próxima estación? ¿Que colectivo te lleva directo al mismo lugar? ¿Vale la pena pagar por un auto?

~Entonces: ¿Qué hicieron esas miles de personas que todos los días usan la estación que cierra? ~

Para obtener una base firme desde donde responder estas preguntas y ordenar la [miríada de dimensiones](https://cenital.com/la-regla-google-maps-del-transporte-publico-como-ofrece-auto-o-bondi/) que guían la decisión de las personas vamos a comenzar por el subte. Para ello necesitamos poder responder tres preguntas: ¿Cuándo cerró cada estación? ¿cuántos de sus pasajeros eligieron ir hasta una estación vecina? y ¿cuántos volvieron cuando la estación reabrió?
No vamos a entrar todavía en quienes eligieron otro medio de transporte diferente, eso también se mezcla con [otros problemas](https://ria.utn.edu.ar/items/9b995c3c-cfcd-4584-b28c-880ebb29a135) y factores, con cuál es el destino, horario, etc.

# 1. ¿Cuando y cuánto tiempo cerró cada estación?

El primer tema fue encontrar los cierres. Si bien fueron en general publicitados y la información replicada por numerosas notas de medios la recopilación de todas las obras, la fecha en la que comenzaba y debería terminar cada una deja lugar a errores. Determinar cuánto fue planificado originalmente y cuánto tiempo estuvo realmente cerrada es un laberinto lleno de buenas intenciones, demoras, contradicciones y promesas. Por ello decidí desde temprano que la única fuente de verdad para todo esto sería un solo dataset: el dato de [pasajes registrados por cada molinete de la red de subte](data.buenosaires.gob.ar/dataset/subte-viajes-molinetes) desde enero 2022 hasta septiembre 2026 (último dato publicado a la fecha).^1b

La consigna es relativamente sencilla: cada vez que una estación no reporta actividad por una cierta cantidad de días seguidos podemos asumir que estuvo cerrada, y así también evitamos incluir paros o cierres parciales por otros motivos. Con ello y algunos análisis extra encontramos que desde principios de 2023^2 y hasta septiembre de 2026 cerraron por obras unas 25 estaciones en el marco del plan de renovación; estaciones que en conjunto ingresan 193 mil **pasajes pagos** en un día hábil promedio normal, lo cual es un cuarto (26%) del promedio de toda la red en un día hábil (744 mil pasajes en promedio).^3

F01, F02, F03, en carrousell?

Del análisis excluyo a propósito al cierre completo de la línea D, debido a que es poco útil para contestar la pregunta sobre las estaciones vecinas. Por este y otro motivo metodológico respecto de la línea de base de usuarios también queda afuera Facultad de Medicina, tocada por el cierre total de la D. También corren el mismo destino las estaciones que al finalizar la serie de tiempo de los datos aún seguían cerradas, ya que implican no poder contestar la tercera pregunta. Ambas decisiones responden a limitar el riesgo de introducir ruido a los datos. 

# 2.¿Cuántos pasajeros decidieron ir hasta una estación vecina?

Supongamos que mi trayecto implica tomar algún tren hasta la estación retiro y de alli llegar hasta, por ejemplo (y sin sesgo alguno), la Facultad de Cs. Sociales de la UBA (o alguna de las otras facultades entre las Avenidas Independencia y San Juan). En un día típico podría, por costumbre, tomarme la línea C hasta alguna de las estaciones homónimas a dichas avenidas, ambas supongamos a distancia similar de mi destino. Si un día cierra la estación retiro de la línea C, podría entonces subirme a la línea E en el mismo lugar, o caminar hasta la estación Gral. San Martin para tomarme la línea que conozco, o utilizar otro medio de transporte.Suponiendo que la menor fricción para la mayor cantidad de usuarios es continuar utilizando el subte, debería darse un incremento notable de los pasajes en las estaciones vecinas.

La forma más directa de responder sería mirar cuánta gente entraba por las vecinas el mes antes del cierre y compararla con la que entró durante. El problema es que entre un mes y otro cambian muchas cosas además del cierre. En enero el subte se vacía y en marzo se vuelve a llenar con las clases. Un mes con cinco domingos y un feriado tiene menos pasajes que uno sin ninguno. Si una estación cierra en marzo y sus vecinas suben respecto de febrero y no se compensa, no habría forma de saber cuánto de esa suba es el cierre y cuánto es el comienzo de clases. Sumado a esto en los últimos años la tarifa subió seguido: [entre febrero y diciembre de 2024 pasó de $125 a $832](https://observatoriociudad.org/informe-sobre-la-evoluci%C3%B3n-de-pasajeros-y-la-tarifa-del-subte-de-la-ciudad-de-buenos-aires-en-la-%C3%BAltima-d%C3%A9cada-2015-2025), y la red fue perdiendo un 14,5% de pasajeros pagos en 2024 respecto de 2023 y llegando a una caída de casi el 20% en 2026^4. 

Para separar las dos cosas necesito saber cuánta gente habrían tenido las vecinas si no cerraba nada. Eso no se puede ver, pero se puede estimar con otras estaciones que pasaron por lo mismo, menos el cierre. Usé las que están a entre un kilómetro y medio y tres kilómetros de la estación cerrada. Están lo bastante lejos para que los cambios que experimentan no estén relacionados al cierre, y lo bastante cerca para tener la misma época del año, los mismos feriados y la misma tarifa.

La cuenta tiene dos pasos. Primero, el punto de partida de cada estación: su promedio de pasajes por día en las cuatro semanas anteriores al cierre, con fines de semana y feriados incluidos. Como son cuatro semanas justas, cada día de la semana pesa lo mismo. Después comparo cuánto se movieron las vecinas desde ese punto con cuánto se movió el grupo de comparación en las mismas fechas. Por ejemplo, si el grupo de comparación bajó 10%, espero que las vecinas también bajen 10%. Si en cambio se quedaron igual, están 11% por encima de lo esperado, y eso es lo que le atribuyo al cierre.

[f04](../publicar/figuras/f04-comparacion-bulnes.png)

Antes de creerle a la cuenta, la probé en semanas la probé en las semanas del año anterior a cada cierre, dejando afuera las que tenían otro cierre cerca: Ahí las vecinas tendrían que dar justo lo esperado, y dan entre 1 y 2% por debajo. 

## Entonces, cuánta gente camina hasta las estaciones vecinas?

Mientras dura el cierre, las estaciones a menos de un kilómetro registran alrededor de 16% más entradas de lo esperado.

![Las vecinas de cada cierre, por encima de lo esperado, una fila por cierre](../publicar/figuras/f06-vecinas-por-cierre.png)

En 16 de los 18 cierres medibles^5 las vecinas quedan arriba de lo esperado, y en 14 de ellos por casi 9% o más. El aumento aparece en el primer mes y después no cambia. Esto vale para las estaciones hasta 1km de distancia, lo que tiene sentido para una caminata. 

ay cuatro cierres en los que las vecinas casi no se mueven, o bajan: General San Martín (C), Pasteur (B), Pueyrredón y Uruguay (B). En esos miré las mismas vecinas, en las mismas fechas, en un año sin cierres cerca.

En General San Martín las vecinas quedan 11% abajo, pero un año antes, sin ningún cierre, habían bajado casi lo mismo: 11,7%. Retiro, Carlos Pellegrini y Florida caen todos los años entre febrero y marzo más que el resto de la red. Una vez descontada la temporada, las vecinas quedan en cero. Pasteur da casi cero los dos años. En esos dos casos la gente no parece haber ido a las vecinas. En Pueyrredón pasa al revés: un año antes las vecinas habían bajado 8%, así que ese cero esconde una suba de unos 8 puntos. Uruguay no tiene un año limpio para comparar.




![Entradas que reaparecen hasta cada distancia de la estación cerrada, de 0 a 1500 metros](../publicar/figuras/f07-hasta-donde-va.png)

Traducir ese 16% a la gente de la estación cerrada es más difícil. De cada 100 entradas que tenía, entre 35 y 56 reaparecen en las vecinas. La diferencia entre los dos números son vecinas que en ese momento también estaban cerca de otro cierre, y no hay forma de saber de cuál de los dos venía su gente. **En resumen, entre un tercio y la mitad de las personas afectadas por un cierre permanecen en la red de subte.**

![Barra de 100 entradas partida en tres: 35 en las vecinas, 21 en vecinas que también reciben de otro cierre y 44 que no aparecen](../publicar/figuras/f08-de-cada-100.png)

Cierre por cierre, el número es todavía menos preciso, porque una estación chica suele estar rodeada de vecinas mucho más grandes. Las de Piedras, por ejemplo, suman 25 veces sus entradas: una variación del 1% en esas vecinas, que es ruido común, equivale a la cuarta parte de toda la gente de Piedras.

![Cuántas veces más entradas tienen las vecinas que la estación, una barra por cierre, con Piedras destacada](../publicar/figuras/f09-tamano-de-las-vecinas.png)


# El hijo pródigo: ¿Cuántos vuelven y a qué ritmo?


# Pies de pagina
^1b 1b Pueden consultar los detalles y peripecias de la limpieza de los datos (y de todo el análisis) en el [proyecto de github](https://github.com/jpcib/subte-cierres)
^1. Según la estimación promedio de usuarios diarios (día habil) de cada estación en base al pago en molinetes. El total afectado es seguramente mayor ya que on incluimos a quienes utilizaban esas estaciones como destino. Tampoco incluyo al cierre de la estación Fmed ni el cierre de la línea D. Este número también tuvo en cuenta la estacionalidad durante el cierre como se verá más adelante en el análisis.
^2. https://buenosaires.gob.ar/gcaba_historico/subte/noticias/plan-de-renovacion-de-estaciones-el-subte-lanzo-una-nueva-licitacion-para-la-segunda
^3. Si consideramos que la gran mayoria de los pasajes de un día hábil promedio son personas que hacen un viaje de ida y vuelta (es decir que pagan dos veces), podemos a grosso modo estimar un entre 370 y algo más de 400 mil usuarios únicos, por lo que los cierres podrían haber afectado a algo menos de la mitad de los usuarios de toda la red de subte. (Son cuentas completamente discutibles y a ojo, para pensar si hay una mejor manera de estimar usuarios únicos en base a matriz origen-destino encima de los cierres, etc, etc.)
^4. Mediana de los pasajes pagos de un día hábil de enero a septiembre, solo días con las seis líneas funcionando: 819 mil en 2023, 701 mil en 2024, 697 mil en 2025 y 658 mil en 2026. Incluye las estaciones cerradas por obras, así que una parte de la caída es la que mide este análisis. Si se toman también los pasajes franquiciados la caída va entre el 13,2% y el 14,4% para 2024 y 2026 respectivamente. Tarifa: [Observatorio Ciudad](https://observatoriociudad.org/informe-sobre-la-evoluci%C3%B3n-de-pasajeros-y-la-tarifa-del-subte-de-la-ciudad-de-buenos-aires-en-la-%C3%BAltima-d%C3%A9cada-2015-2025/).
^5. Se cae la estación Loria (A), todas sus vecinas a menos de 1km se encontraban cerca de otro cierre, queda alcanzada por la regla de exclusión. Para resumir de los 25 cierres en el período: 5 no terminaron, Facultad de medicina tiene el cierre de la D completa, y Loria.