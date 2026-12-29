# Exploración de RQ1, RQ2a y RQ2b: qué se sostiene y qué no

**Rama:** `explore/rq1-rq2-robustness`. **Plan escrito el 2026-12-29, antes de correr nada de lo que sigue.**

## 1. Para qué

Decidir, antes de escribir el capítulo, qué afirmaciones de RQ1 (formación de la red), RQ2a (posiciones) y RQ2b (defección) resisten sus mejores objeciones, y encontrar diseños mejores donde los haya. Un resultado que se cae es tan útil como uno que se sostiene.

Fuera de alcance: RQ3a y RQ3b (en pausa; ver Parte IV de `revision-critica.md`).

## 2. Las afirmaciones en juego

| | Afirmación actual | Fuente |
|:--|:--|:--|
| RQ1-i | Compartir distrito multiplica por 12 las odds de co-firmar | §3.1, Tabla 2 (`code/12`) |
| RQ1-ii | Lista e ideología organizan la firma; las credenciales no | §3.1, §3.3, §3.5 |
| RQ1-iii | La familiaridad de pares es el mejor predictor de la próxima coalición | §3.3, Tabla 7 (`code/21`) |
| RQ1-iv | Los pares repetidos faltan en las 7 comisiones ("firma de la tabula rasa") | §3.5, Tabla 8 (`code/43`) |
| RQ2a | Los co-firmantes recientes atraen la posición propia: $\hat\lambda \approx 0.022$ | §4.1, Tabla 9 (`code/46`, `code/48`) |
| RQ2b-i | La defección se agrupa por lazos de co-firma más allá del bloque: $\phi = 8.75$ | §4.2, Tabla 10 (`code/15`, `code/47`) |
| RQ2b-ii | La transportan los novatos | §4.2 y Anexo C (`code/36`, `code/47`) |

## 3. Reglas

1. **Primero reproducir.** Cada línea base se reproduce antes de modificarla.
2. **El criterio va antes que el resultado.** Cada prueba declara qué resultado la haría sostener, matizar o caer.
3. **Todo se registra**, incluido lo que falla y lo que sale nulo. La sección 6 lleva la cuenta de especificaciones probadas.
4. **Nada se sobrescribe.** Scripts nuevos en `code/60-*` en adelante; salidas con prefijo `EXP_` en `results/tables/` y `results/figures/`. El reporte principal no se edita en esta rama.
5. Una prueba nula se acompaña de su poder: el efecto mínimo que habría detectado.

## 4. Objeciones y pruebas

Prioridad A = puede cambiar el titular. Las listas son un punto de partida, no un límite.

### RQ1. Formación

- **1.1 (A) La magnitud del distrito.** El OR de 12.4 compara una coalición sin coterráneos con una formada *solo* por ellos. Ese salto no existe en los datos: el percentil 99 de la proporción entre firmantes es 0.27. Un coterráneo entre 15 firmantes equivale a un OR de 1.18. Además, sin controles, 27.5% de los firmantes y 26.5% de los no firmantes tienen algún coterráneo en la coalición. Re-expresar con cantidades comparables (un coterráneo más; efecto marginal medio; conteo e indicador en vez de proporción) y verificar de dónde sale la señal.
  *Cae si* el efecto de un coterráneo, con la especificación de conteo, no se distingue de cero.
- **1.2 (A) Los pares repetidos.** `gwdsp` en una red bipartita cuenta a la vez pares de personas y pares de documentos, y se estima por MPLE. Comparar la repetición de pares de personas, por separado, con una referencia que conserve firmas por persona y firmantes por documento (y otra que conserve además bloque y comisión), y con términos separados por modo.
  *Cae si* los pares de personas se repiten igual o más que en la referencia.
- **1.3 (A) ¿Familiaridad o afinidad estable?** Si se baraja el orden de las iniciativas y el efecto de la familiaridad queda igual, no mide acumulación sino parecidos no observados. Probar además sin el día del plazo (36% de los eventos) y sin fechas imputadas.
  *Cae si* el efecto observado está dentro de la distribución barajada.
- **1.4 (B) Peso relativo.** Los coeficientes tienen escalas distintas. Comparar bloques de variables por capacidad predictiva fuera de muestra (entrenar con las iniciativas tempranas, predecir las tardías) y por lo que se pierde al quitar cada uno.
- **1.5 (B) El tema.** Separar "nos juntó el tema" de "nos elegimos", dentro de cada comisión. Separar también a quien redacta de quien adhiere.

### RQ2a. Posiciones

- **2a.1 (A) ¿Red o bloque?** El modelo tiene efectos fijos de fecha, no de bloque × fecha. Si los bloques se mueven juntos, $\hat\lambda$ puede ser convergencia del bloque.
  *Cae si* $\hat\lambda$ no se distingue de cero con efectos fijos de bloque × fecha.
- **2a.2 (A) Red placebo.** Repetir con redes donde cada convencional recibe los lazos de otro de su mismo bloque y posición parecida.
  *Cae si* el $\hat\lambda$ observado está dentro de la distribución placebo.
- **2a.3 (A) El estimador bajo la nula.** Simular votaciones sin influencia (con bloques, comisiones y posiciones realistas), re-estimar el dynIRT y correr la familia completa: ¿cuántas veces aparece $\hat\lambda \geq 0.022$? Cubre a la vez el suavizado del dynIRT, el sesgo de Nickell y la reversión a la media ($\hat\beta \approx -0.7$).
- **2a.4 (A) Posiciones sin votos compartidos.** Estimar mi posición y la de mis vecinos con mitades distintas de las votaciones, y con ventanas que no se solapen, para que no compartan error ni futuro.
- **2a.5 (B) La unidad.** Cada persona aparece en el panel de las siete comisiones, con cambios de posición que se solapan. Probar una fila por persona y fecha, efectos fijos persona × comisión y agrupamiento doble de errores.
- **2a.6 (B) Diseño por pares.** ¿Dos convencionales votan más parecido *después* de su primera co-firma que antes, comparados con pares similares que no firmaron juntos? Usa los votos directamente, sin puntos ideales.
- **2a.7 (C)** Co-evolución de red y posiciones (SAOM), solo si lo anterior lo justifica.

### RQ2b. Defección

- **2b.0 (A) Reproducibilidad.** El modelo final del reporte ($\phi = 8.75$, con bloque × votación y marginalidad) no lo genera ningún script: `code/47` termina en el modelo con distancia al corte (8.78). Reconstruirlo.
- **2b.1 (A) Placebo previo a la red.** Hay votaciones desde julio de 2021 y las iniciativas empiezan en noviembre. ¿Los *futuros* co-firmantes ya defeccionaban juntos? El $\phi$ del período completo (11.06) es casi igual al de la era de normas (11.21).
  *Cae como influencia si* el $\phi$ previo a la red es comparable; quedaría como homofilia.
- **2b.2 (A) Pares antes y después.** Con efecto fijo por par, ¿sube la co-defección tras la primera co-firma?
- **2b.3 (A) Ideología fina.** Dentro del bloque, los co-firmantes piensan parecido, y una votación parte al bloque por ideología. Controlar por la probabilidad de defección que predice el modelo de votación (una y dos dimensiones), y permutar dentro de bloque × votación × tramo ideológico.
  *Cae si* $\phi$ queda dentro de esa permutación.
- **2b.4 (A) Benchmark comparable.** El 6.0 permutado corresponde al modelo con efectos fijos de votación (11.21), no al final (8.75). Calcular la permutación del modelo final.
- **2b.5 (B) Magnitud legible.** Traducir $\phi$ a puntos de probabilidad (un co-firmante más que rompe). Revisar el sesgo por miles de efectos fijos en un logit y por la exposición que excluye al propio $i$.
- **2b.6 (B) Futuro como falsificación.** ¿Predice mi defección de hoy la de mis co-firmantes en la votación *siguiente*, tanto como la de la anterior?
- **2b.7 (B) Los novatos.** ¿La diferencia entre novatos y experimentados resiste 2b.3 y no es composición de bloque (los experimentados son 35)?

## 5. Resultados

*(Por completar. Una fila por prueba.)*

| Prueba | Resultado | Veredicto (se sostiene / se matiza / cae / no concluyente) | Script |
|:--|:--|:--|:--|

## 6. Registro

*(Por completar: hora, qué se corrió, cuánto tardó, qué se decidió y por qué. Incluye lo descartado.)*

## 7. Recomendación

*(Por completar: qué afirmar en RQ1, RQ2a y RQ2b, qué cambiar en el reporte y qué queda abierto.)*
