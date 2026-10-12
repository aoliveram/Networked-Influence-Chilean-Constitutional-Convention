---
title: "Collaboration Networks in a Tabula Rasa Legislature"
subtitle: "Tie Formation, Voting Behavior, and Legislative Success in Chile's Constitutional Convention (2021--2022)"
author: "A. Olivera, J. Fábrega"
date: \today
geometry: "margin=2.5cm"
fontsize: 10pt
colorlinks: true
linkcolor: teal
toc: true
toc-depth: 2
header-includes:
  - \usepackage{amsmath}
  - \usepackage{amssymb}
  - \usepackage{booktabs}
---

# 1. La pregunta y el caso

La Convención Constitucional chilena (julio 2021 -- julio 2022) permite observar algo que casi nunca se observa: cómo se organiza la colaboración política desde cero. A diferencia de una legislatura ordinaria, donde las redes son el sedimento de décadas de carreras y disciplinas de partido, la Convención partió sin jerarquías heredadas: una mayoría inédita de independientes, 17 escaños reservados para pueblos originarios, un órgano que se disolvía al entregar el texto (sin "sombra del futuro" electoral), y reglas escritas por los propios convencionales.

Dos de esas reglas estructuran el estudio. Primero, cada iniciativa convencional constituyente requería entre 8 y 16 patrocinantes: firmar era formar una coalición visible, fechada y acotada. Segundo, cada norma constitucional necesitaba dos tercios de los convencionales en ejercicio en el Pleno (103 de 154), mientras que dentro de las comisiones bastaba mayoría simple: nacer era barato, sobrevivir era caro. La Figura 1 ubica los hitos y las ventanas de datos que usa cada modelo sobre el calendario real del proceso.

![Figura 1. Hitos de la Convención y ventanas de datos del estudio, sobre el eje temporal real.](../results/figures/cc_timeline.pdf){width=100%}

Sobre ese escenario hacemos tres preguntas:

- RQ1 (formación): ¿qué organiza la decisión de co-firmar entre extraños? En particular, ¿cuánto se puede predecir con lo que ya se sabía de cada convencional *antes* de que la Convención empezara — su distrito, su lista, su profesión, su experiencia — y cuánto requiere lo que ocurrió adentro?
- RQ2 (efectos sobre las personas): ¿la red mueve las posiciones de los convencionales (influencia), o los convencionales eligen la red según sus posiciones (selección)? ¿Y mueve su conducta?
- RQ3a (efectos sobre los textos): ¿qué hace que un artículo sobreviva hasta el borrador final — y cuánto de eso se debe al grupo concreto de convencionales que firmó la iniciativa que lo contenía (su "coalición firmante", que no debe confundirse con la lista electoral)?
- RQ3b (efectos sobre las personas): ¿importa el contexto en que nace una iniciativa para el éxito de sus autores — es el éxito individual atribuible al individuo?

## 1.1 El argumento, contado de corrido

Antes de los modelos, el argumento completo en una página — el orden en que este reporte debe leerse y contarse.

La Convención fue un laboratorio casi perfecto para una pregunta que la sociología de redes persigue hace décadas: ¿qué organiza la colaboración cuando no hay historia acumulada que la organice? En una legislatura normal, la respuesta está contaminada — las redes de hoy son el sedimento de carreras, comités y favores de veinte años. Aquí no: mayoría de novatos, órgano que se disuelve al terminar, reglas escritas por los propios miembros. Lo que se observe emerger, emergió de lo que la gente *traía puesto*.

Primer acto — qué traían puesto que formó la red. Tres cosas, todas anteriores al primer día: el territorio (compartir distrito multiplica por doce las odds de co-firmar — y es un fenómeno de derecha y centro: la izquierda organizada coordina por lista, no por geografía), la etiqueta electoral (todas las listas coordinan el patrocinio con fuerza similar, la lista improvisada igual que el pacto tradicional — aunque ninguna compra unidad de *voto* más allá de su alineamiento), y la afinidad ideológica. Y una cosa que no formó nada: las credenciales. Los abogados no eligen abogados — en ningún bloque político, bajo ninguno de nuestros tres diseños (elección, dinámica, estructura); los junta el tema, no la preferencia. Y el resto del perfil personal — género, edad, nivel educativo — tampoco organiza la firma: nada de lo que dice un currículum predice con quién se escribe.

Segundo acto — el capital relacional se acumula. Con fechas en la mano, el mejor predictor de la próxima coalición no es ningún atributo: es qué *pares* ya habían firmado juntos. La Convención se tejió de a dos — se reclutaban duplas consolidadas, no equipos completos — y aun así la afinidad ideológica conserva toda su fuerza: conocerse y parecerse operan a la vez, sin que uno sea espejismo del otro.

Tercer acto — qué compra ese capital. Tres respuestas distintas, y ahí vive la contribución del estudio. ¿Mueve las *posiciones*? Poco, pero sí — y solo donde había espacio para moverse: en la era de normas, cada convencional se acomoda hacia la posición de sus co-firmantes *recientes* (cierra en torno al 2% de la distancia por onda, igual con memorias de dos semanas, un mes o seis semanas), y la firma de la selección — el futuro de la red prediciendo el cambio de hoy — desaparece bajo un reloj estricto: un componente de influencia, con la homofilia latente como alternativa que ningún diseño observacional descarta (sección 4.1; la ruta original con el termómetro estándar y su nulo global, en el Anexo A). ¿Compra *conducta*? Sí: cuando alguien rompe con su bloque, rompe acompañado de sus co-firmantes — el doble de lo que la mecánica de bloques explica, más fuerte entre comisiones distintas que dentro de la propia, y transportado por los pares novatos, no por los senior. ¿Compra *textos*? Sí: sobreviven los artículos de coaliciones relacionalmente consolidadas (equipos con historia de co-firma) — y de nuevo, no los de coaliciones con más títulos.

Y el cierre, que devuelve todo a la institución: la aritmética del 103. Con posiciones que apenas se acomodan (la reversión a la media domina su movimiento), la geometría era destino. La regla de 2/3 fijó un pívot ($\theta_{(103)} = -0.15$), y la supervivencia de los artículos dibuja exactamente lo que esa aritmética predice: el premio a ensancharse vive en las coaliciones de izquierda que aún alcanzan el pívot estirándose (máximo en el segundo quintil), y el punto dulce del éxito no está sobre el pívot sino un poco a su izquierda — el centro de masa de la mayoría que redactaba. En una frase: se colaboró por cercanía, se ganó por amplitud; y la red fue el mecanismo por el que una regla de quórum se volvió comportamiento.

# 2. Datos

Todo el material proviene del registro documental de la Convención, procesado en un pipeline reproducible (los datos viven como snapshot versionado dentro del repositorio).

- Actores: los 154 convencionales, con perfil curado por doble fuente (BCN y Wikipedia, con capa de validación manual). Covariables:
    - género; profesión de abogado/a (39% de la Convención); experiencia institucional previa (haber sido parlamentario/a, alcalde/sa, concejal/a, ministro/a u otro cargo público antes de jul-2021);
    - grado académico en escala 0--3 (0 = sin estudios universitarios terminados, 1 = educación superior, 2 = magíster, 3 = doctorado);
    - distrito electoral (28 distritos; para los 17 escaños reservados, su pueblo originario — 10 pueblos);
    - lista electoral de origen, agrupada en conglomerados (Vamos por Chile 37, Apruebo Dignidad 28, Lista del Apruebo 25, Lista del Pueblo 23, escaños reservados 17, Independientes No Neutrales 3, otras listas locales 21); la agrupación sigue el pacto electoral de origen y difiere en los bordes de la de Fábrega (2022, *Revista de Ciencia Política* 42(1)), cuya Tabla 1 usa una categoría residual "Otras candidaturas fuera de pacto" (10 escaños, "Izquierda y Centro-Izquierda") sin enumerar su composición en el texto — el material suplementario del artículo codifica 15 convencionales como "O"; nuestro "otras listas locales" (21) es más ancho porque agrupa por lista de registro, no por orientación (el crosswalk fino está anotado como pendiente);
    - comisión temática de pertenencia.
- Iniciativas: 995 ingresadas a la plataforma oficial de la Convención entre nov-2021 y feb-2022, con la lista de firmantes armonizada al padrón de 154.
    - 947 tienen entre 2 y 16 firmantes-persona y forman el set de análisis; 46 registran más de 16 firmantes — imposible bajo la regla del reglamento — y quedan excluidas mientras se auditan como duplicaciones de documentos transversales entre comisiones; 2 tienen un solo firmante recuperable.
    - Todas tienen fecha de ingreso (3-nov-2021 al 2-feb-2022; 123 del set de análisis con fecha imputada desde las notas del propio registro). 339 — un 36% — ingresaron el día del plazo final.
    - 827 del set de análisis tienen comisión temática asignada en la plataforma; las 120 restantes entran a la red agregada y al modelo de eventos, pero no a los análisis por comisión.
- Red de co-patrocinio: la proyección de las firmas sobre pares de convencionales.
    - 154 nodos y 6.946 aristas; el peso $w_{ij}$ = número de iniciativas que $i$ y $j$ co-firmaron.
    - Firmar no escasea para el firmante: mediana 62 iniciativas firmadas por convencional, máximo 227 (Figura 2a).
    - El tope legal de 16 patrocinantes se llenaba con frecuencia: es el valor modal (Figura 2b).
- Trazabilidad de textos: 1.809 artículos génesis con desenlace conocido frente al borrador del 14-mayo-2022.
    - 498 artículos llegaron al borrador (tasa de supervivencia 20%); el resto murió en comisión o en el Pleno.
    - Cada artículo conserva su texto original, sus autores y el historial fechado de indicaciones que recibió.
- Votaciones: 4.707 votaciones nominales del Pleno (jul-2021 a jun-2022), base del voto revelado y de los puntos ideales.

![Figura 2. (a) Iniciativas firmadas por convencional; (b) firmantes por iniciativa, con la regla 8--16.](../results/figures/signature_distributions.pdf){width=100%}

Las siete comisiones temáticas difieren fuertemente en composición y en productividad — diferencias que los modelos explotan y controlan:

**Tabla 1 — Las siete comisiones temáticas: composición y producción documental.**

| | Nombre (corto) | Miembros | % abog. | % exper. | Edad | Grado (0--3) | Iniciativas | Ondas ind. | Indicaciones | Ind. multifirm. |
|:-:|:---|:-:|:-:|:-:|:-:|:-:|:-:|:-:|:-:|:-:|
| C1 | Sistema Político | 25 | 60 | 36 | 42.2 | 1.44 | 89 | 4 | 365 | 266 |
| C2 | Principios Const. | 18 | 22 | 22 | 45.8 | 1.28 | 114 | 3 | 53 | 1 |
| C3 | Forma de Estado | 30 | 37 | 40 | 45.1 | 1.43 | 51 | 6 | 241 | 212 |
| C4 | Derechos Fund. | 30 | 30 | 13 | 45.9 | 1.03 | 283 | 5 | 395 | 154 |
| C5 | Medio Ambiente | 19 | 21 | 16 | 44.7 | 1.26 | 133 | 5 | 559 | 0 |
| C6 | Sist. de Justicia | 17 | 88 | 18 | 42.6 | 1.65 | 93 | 6 | 381 | 317 |
| C7 | Conocimientos | 15 | 13 | 0 | 51.7 | 1.33 | 64 | 8 | 332 | 54 |

(Iniciativas = con 2--16 firmantes asignadas a la comisión en la plataforma; otras 120 del set de análisis no tienen comisión asignada. Ondas ind. = número de informes de indicaciones de la comisión. Indicaciones = actos de enmienda registrados con autoría, deduplicados. Ind. multifirm. = el subconjunto de esas indicaciones con dos o más firmantes — las únicas que agregan lazos a la red de la sección 4. Los ceros de C5 son una limitación de registro: sus indicaciones fueron colectivas pero los informes anotan solo al primer firmante.)

La Figura 3 pone la columna de producción en barras: las iniciativas con dos o más firmantes (sólido) sobre los artículos génesis en que se descompusieron (translúcido).

![Figura 3. Iniciativas (sólido) y artículos génesis (translúcido) por comisión, con dos o más firmantes.](../results/figures/initiatives_per_commission.pdf){width=85%}

La diferencia de composición más visible es la de los abogados, y conviene retenerla desde ya porque reaparece en la sección 3.4: la Figura 4 muestra el promedio de la proporción de abogados de las coaliciones firmantes de cada comisión, contra la línea de la tasa global (39%).

![Figura 4. Promedio de la proporción de abogados de las coaliciones firmantes, por comisión; la línea roja marca la proporción de abogados en la Convención completa.](../results/figures/lawyer_share_by_commission.pdf){width=62%}

Las dos figuras siguientes muestran la materia prima de las redes del estudio. La Figura 5 es la red bipartita génesis completa: arriba las 947 iniciativas (coloreadas por comisión), abajo los 154 convencionales ordenados por punto ideal, y un trazo por cada firma — a simple vista, las firmas no cruzan el espectro al azar. La Figura 6 es el calendario de las indicaciones: cada barra es un día de informe de comisión, con el total de indicaciones fechadas (claro) y las multi-firmantes (sólido) — las únicas que agregan lazos a la red dinámica de la sección 4; ahí se aprecia también la limitación de registro de C5 (actividad alta, cero multi-firmante).

![Figura 5. El co-patrocinio génesis como red bipartita: iniciativas arriba (por comisión), convencionales abajo (ordenados por punto ideal), un trazo por firma.](../results/figures/bipartite_initiative.pdf){width=100%}

![Figura 6. Indicaciones por fecha de informe y comisión: total fechado (claro) y multi-firmantes (sólido).](../results/figures/indication_events_timeline.pdf){width=100%}

## 2.1 Cómo medimos la ideología

Usamos dos mediciones, con papeles deliberadamente distintos (sus ventanas están en la Figura 1).

Ideología pre-red. Puntos ideales en dos dimensiones estimados con W-NOMINATE usando solo las votaciones del primer mes del Pleno (147 votaciones, jul--ago 2021), replicando el diseño de Fábrega (2022) casi exactamente (clasificación correcta 89.4% / 91.6%). Esa ventana es anterior a las comisiones temáticas (octubre), a las iniciativas (noviembre en adelante) y a la regla de 2/3 (operativa desde febrero; todo el primer mes se votó por mayoría). Por eso $\theta_1$ (izquierda--derecha; negativo = izquierda) y $\theta_2$ (el eje que separa a los escaños reservados del clivaje clásico) pueden usarse como covariables exógenas: nada de la red que estudiamos existía cuando se generaron. De aquí sale también el pívot de 2/3: ordenados los 154 valores de $\theta_1$ de izquierda a derecha, el convencional en la posición 103 marca $\theta_{1,(103)} = -0.15$ — el punto que cualquier coalición ganadora necesita alcanzar.

Voto revelado dinámico. Un modelo dinámico de puntos ideales (dynIRT, unidimensional) sobre las 4.707 votaciones produce una trayectoria $\theta_{i,t}$ por convencional en 91 períodos. Como después de agosto el Pleno vota bajo reglas y agendas cambiantes, esta serie se interpreta como comportamiento de voto revelado, no como ideología latente pura; es el insumo de la sección 4. Las trayectorias se ven en las Figuras 7 y 8: la primera muestra el abanico completo de trayectorias individuales de $\theta_{i,t}$ (y el tamaño del cambio por onda, debajo); la segunda, las mismas trayectorias promediadas por comisión.

![Figura 7. Trayectorias del voto revelado dinámico $\theta_{i,t}$ (arriba) y magnitud del cambio por onda (abajo).](../results/figures/positions_dynamics.pdf){width=100%}

![Figura 8. Voto revelado medio por comisión a lo largo de los períodos.](../results/figures/positions_dynamics_by_commission.pdf){width=100%}

# 3. RQ1 — La formación de la red

## 3.1 El modelo de elección de firma

Una iniciativa de 16 firmantes es un solo acto político, no 120 parejas independientes. Por eso el modelo base trata cada iniciativa $a$ como un menú frente al cual cada uno de los 154 convencionales decide firmar o no. La decisión se representa con una utilidad latente

$$U_{ia} = \beta^\top x_{ia} + \alpha_a + \varepsilon_{ia},$$

donde $x_{ia}$ es el vector de covariables que describe la relación del convencional $i$ con la coalición firmante $S_a$; $\alpha_a$ es un efecto fijo de la iniciativa (todo lo que la hace atractiva en sí: tema, redactor, momento); y $\varepsilon_{ia}$ es un shock idiosincrático. Las covariables, cada una definida sobre la coalición sin contar al propio $i$ ("leave-one-out"):

- $d^{\theta_1}_{ia} = |\theta_{1i} - \bar\theta_{1,S_a}|$ y $d^{\theta_2}_{ia}$: distancia de $i$ a la posición media de la coalición en cada dimensión.
- $comision_{ia} \in \{0,1\}$: si $i$ pertenece a la comisión temática del texto. Cualquier convencional podía patrocinar iniciativas de cualquier comisión, y de hecho lo hacía: el 72% de las firmas observadas proviene de convencionales de otra comisión. La variable mide, entonces, una inclinación real y no una restricción: los miembros de la comisión son el 12% del pool de candidatos pero aportan el 28% de las firmas.
- $lista^c_{ia} \in \{0,1\}$: si la lista de $i$ coincide con la lista mayoritaria de la coalición, con un coeficiente $\lambda_c$ distinto por conglomerado $c$.
- $distrito_{ia} \in [0,1]$: proporción de la coalición que comparte distrito (o pueblo originario) con $i$.
- $abogado_{ia} = abogado_i \times$ (proporción de abogados en $S_a$), y análogos para experiencia y género.
- $d^{grado}_{ia} = |grado_i - \overline{grado}_{S_a}|$: distancia en credenciales educativas.
- $d^{edad}_{ia} = |edad_i - \overline{edad}_{S_a}|/10$: distancia de edad a la coalición, en décadas.

El modelo de regresión efectivamente estimado es el logit condicional de McFadden: la probabilidad del conjunto de firmantes observado, condicional a su tamaño, es

$$P\big(S_a \,\big|\, |S_a|\big) = \frac{\exp\big(\sum_{i \in S_a} \beta^\top x_{ia}\big)}{\sum_{R \subseteq \{1..154\},\, |R| = |S_a|} \exp\big(\sum_{i \in R} \beta^\top x_{ia}\big)},$$

y $\hat\beta$ maximiza $\ell(\beta) = \sum_a \log P(S_a \mid |S_a|)$. Como $\alpha_a$ es común a todos los candidatos de la iniciativa $a$, aparece idéntico en numerador y denominador y se cancela: no hay que estimarlo, y $\beta$ queda identificado solo por comparaciones entre convencionales frente al mismo menú. La suma del denominador se aproxima con el método de Efron (estándar para este diseño), y los errores estándar se agrupan por convencional. Datos: 949 menús $\times$ 154 convencionales = 145.838 decisiones.

La tabla completa, en cuatro bloques: primero los controles (la estructura y las posiciones que se formaron dentro de la Convención), después los tres bloques de observables pre-Convención — listas, territorio, y perfil personal:

**Tabla 2 — Logit condicional de elección de firma (modelo principal).**

```{=latex}
\begin{center}\small
\begin{tabular}{lcccc}
\toprule
Variable & Coef. & OR & EE & $p$ \\
\midrule
\multicolumn{5}{l}{\textbf{\textit{--- Controles: estructura y posiciones formadas en la Convención}}}\\
Misma comisión que el texto & $+0.93$ & 2.5 & 0.05 & $<10^{-72}$ \\
Distancia en $\theta_1$ a la coalición & $-3.64$ & 0.03 & 0.24 & $<10^{-51}$ \\
Distancia en $\theta_2$ a la coalición & $-1.38$ & 0.25 & 0.14 & $<10^{-20}$ \\
\multicolumn{5}{l}{\textbf{\textit{--- Listas electorales (pre-Convención)}}}\\
Misma lista: Escaños Reservados PPOO & $+1.43$ & 4.2 & 0.21 & $<10^{-10}$ \\
Misma lista: Otras listas locales & $+1.33$ & 3.8 & 0.16 & $<10^{-16}$ \\
Misma lista: Lista del Pueblo & $+1.07$ & 2.9 & 0.16 & $<10^{-10}$ \\
Misma lista: Lista del Apruebo & $+1.05$ & 2.9 & 0.19 & $<10^{-7}$ \\
Misma lista: Vamos por Chile & $+0.94$ & 2.6 & 0.21 & $<10^{-4}$ \\
Misma lista: Apruebo Dignidad & $+0.93$ & 2.5 & 0.14 & $<10^{-9}$ \\
\multicolumn{5}{l}{\textbf{\textit{--- Territorio (pre-Convención)}}}\\
Afinidad de distrito/pueblo & $+2.52$ & 12.4 & 0.56 & $<10^{-5}$ \\
\multicolumn{5}{l}{\textbf{\textit{--- Perfil pre-Convención}}}\\
Afinidad de abogados & $+0.12$ & 1.1 & 0.18 & $0.48$ \\
Afinidad de experiencia previa & $+0.52$ & 1.7 & 0.23 & $0.024$ \\
Distancia de grado académico & $-0.10$ & 0.9 & 0.08 & $0.21$ \\
Distancia de edad (décadas) & $-0.07$ & 0.9 & 0.06 & $0.23$ \\
Afinidad de género & $+0.28$ & 1.3 & 0.16 & $0.093$ \\
\midrule
\multicolumn{5}{l}{AIC = 87.317; \quad pseudo-$R^2$ (McFadden) = 0.209; \quad 947 menús $\times$ 154 = 145.838 decisiones}\\
\bottomrule
\end{tabular}
\end{center}
```

(La lista Independientes No Neutrales, con 3 miembros, nunca es mayoritaria en una coalición y su coeficiente no está identificado.)

Tres lecturas. Primera, la sorpresa territorial: compartir distrito es el predictor pre-Convención más fuerte — pasar de una coalición sin coterráneos a una llena de ellos multiplica las odds de firmar por casi doce. Es conocimiento disponible el día uno: dos convencionales del mismo distrito hicieron campaña en el mismo territorio, comparten electores y problemas locales. Segunda, la lista coordina en todos los conglomerados (todos los $\lambda_c$ entre 0.9 y 1.4, con los escaños reservados y las listas locales en la parte alta): también predecible ex ante. Tercera, las credenciales se parten en dos: ser abogado no organiza la firma en absoluto (y la educación y la edad tampoco), pero la experiencia institucional previa sí — dos personas con carrera pública tienen odds 1.7 veces mayores de terminar en la misma coalición (la sección 3.4 muestra que ese eco no llega a marcar coaliciones reales en el modelo dinámico). Los controles se comportan como se espera: la distancia ideológica es el mayor inhibidor del modelo (una unidad de $\theta_1$ divide las odds por casi 40) y la comisión multiplica las odds por 2.5 — pero son variables *formadas dentro* de la Convención, y por eso las tratamos como controles y no como hallazgo.

¿Los promedios de la Tabla 2 esconden diferencias entre bloques? Que "ser abogado no organiza la firma" en el promedio podría convivir con una derecha que sí se organiza por profesión, o una izquierda que no usa el territorio. La robustez natural: re-estimar el modelo por separado para cada bloque político *del elector* — los menús no cambian (los estratos siguen siendo las iniciativas), solo se restringe la muestra a los convencionales del bloque, así que cada columna es la regla de decisión de ese bloque. Cinco bloques: Derecha (Vamos por Chile, 37 convencionales), Centro-izquierda (Lista del Apruebo + Independientes No Neutrales, 28), Izquierda (Apruebo Dignidad + Lista del Pueblo, 51), Escaños Reservados PPOO (17) y Otras listas locales (21). Una nota técnica: "misma lista" no es identificable dentro de un bloque de un solo conglomerado (todos comparten lista, el indicador no varía dentro del estrato), así que sale de estas especificaciones — la coordinación de lista ya está medida en la Tabla 2.

**Tabla 3 — Logit condicional por bloque político del elector** ($^{+}p<.1$, $^{*}p<.05$, $^{**}p<.01$, $^{***}p<.001$; EE cluster por convencional, completos en `M1_clogit_by_bloc.csv`).

| Variable | Derecha (VC) | Centro-izq (LA+INN) | Izquierda (AD+LdP) | PPOO | Otras |
|:---|:-:|:-:|:-:|:-:|:-:|
| ***— Controles*** | | | | | |
| Misma comisión | $+0.62^{***}$ | $+0.90^{***}$ | $+1.03^{***}$ | $+0.96^{***}$ | $+1.25^{***}$ |
| Distancia en $\theta_1$ | $-5.14^{***}$ | $-2.83^{**}$ | $-0.78$ | $+0.10$ | $-6.05^{***}$ |
| Distancia en $\theta_2$ | $-3.66^{***}$ | $-1.30^{***}$ | $-1.99^{***}$ | $-1.78^{*}$ | $+0.30$ |
| ***— Territorio*** | | | | | |
| Afinidad de distrito/pueblo | $+7.93^{***}$ | $+5.07^{***}$ | $+0.10$ | $-1.35^{+}$ | $+2.37^{+}$ |
| ***— Perfil pre-Convención*** | | | | | |
| Afinidad de abogados | $+0.04$ | $+0.46$ | $-0.00$ | $+0.89$ | $+1.18^{*}$ |
| Afinidad de experiencia | $+0.37$ | $+1.36^{+}$ | $+1.73^{+}$ | $-1.20$ | $-2.86^{**}$ |
| Afinidad de género | $+0.62^{*}$ | $+1.88^{***}$ | $+0.28$ | $+0.03$ | $-0.04$ |
| Distancia de grado | $-0.15$ | $+0.28$ | $-0.32^{*}$ | $+0.11$ | $+0.13$ |
| Distancia de edad | $+0.06$ | $-0.12$ | $-0.24^{**}$ | $-0.11$ | $+0.07$ |

Cuatro heterogeneidades que el promedio escondía. Primera, la territorial es un fenómeno de derecha y centro: enorme en Vamos por Chile ($+7.9$) y en la centro-izquierda ($+5.1$), *nula* en la izquierda organizada (AD+LdP) — que coordina por lista e ideología, no por territorio — y negativa marginal en los PPOO, cuya geografía de pueblos funciona con otra lógica. Segunda, la afinidad de género vive en la centro-izquierda ($+1.88$), con un eco menor en la derecha. Tercera — y responde la pregunta que motivó este corte — el nulo de los abogados es transversal: no hay ningún bloque grande donde los abogados se busquen entre sí. Cuarta, la izquierda es el único bloque que recluta cercano en edad y en credenciales ($-0.24$ y $-0.32$). Y la pendiente ideológica replica desde el lado del elector el gradiente que la tabla siguiente muestra por lista: la derecha casi no cruza distancias; la izquierda las cruza todas.

El mismo gradiente, estimado ahora como pendiente de $\theta_1$ *por lista de la coalición* (efectos principales de lista más interacciones; referencia = Vamos por Chile):

**Tabla 4 — Robustez: pendiente ideológica por lista (interacciones con la distancia en $\theta_1$).**

```{=latex}
\begin{center}\small
\begin{tabular}{lccc}
\toprule
Lista & Pendiente base (VC) & Interacción & Pendiente total \\
\midrule
Vamos por Chile & $-6.10$ & --- & $-6.10$ \\
Independientes No Neutrales & $-6.10$ & $+0.70$ (n.s.) & $-5.40$ \\
Otras listas locales & $-6.10$ & $+1.98$ & $-4.12$ \\
Lista del Apruebo & $-6.10$ & $+2.72$ & $-3.38$ \\
Apruebo Dignidad & $-6.10$ & $+3.03$ & $-3.07$ \\
Escaños Reservados PPOO & $-6.10$ & $+3.23$ & $-2.87$ \\
Lista del Pueblo & $-6.10$ & $+4.17$ & $-1.93$ \\
\midrule
\multicolumn{4}{l}{AIC = 86.787; \quad pseudo-$R^2$ (McFadden) = 0.214}\\
\bottomrule
\end{tabular}
\end{center}
```

La lectura honesta: los PPOO están entre los más planos, pero no solos — la Lista del Pueblo lo es incluso más, y la diferencia entre ambos no es estadísticamente distinguible. El patrón grueso es una asimetría izquierda-derecha: la derecha (VC) casi no cruza distancias ideológicas al firmar; los bloques de izquierda cruzan mucho más. Lo que sigue distinguiendo a los PPOO es la combinación de puentes ideológicos largos con la mayor cohesión interna de lista del modelo ($\lambda = 1.43$).

## 3.2 Las listas: coordinación sin disciplina

¿Funcionaron las listas ad hoc como partidos? Un partido hace al menos dos cosas por sus miembros: los ayuda a coordinar con quién trabajan, y los hace votar juntos.

La primera está medida en la tabla de 3.1, en las filas "Misma lista": cada $\lambda_c$ es el coeficiente del indicador "mi lista coincide con la lista mayoritaria de esta coalición", estimado por separado para cada conglomerado $c$. En palabras: $\lambda_c$ mide cuánto más probable es que un miembro de la lista $c$ firme una iniciativa cuando la coalición ya está dominada por su propia gente — todo lo demás igual, incluida la cercanía ideológica. Es la firma de la coordinación organizacional: si las listas fueran meras etiquetas sin vida interna, sus miembros firmarían con los suyos solo en la medida en que los suyos piensan parecido, y $\lambda_c$ sería cero. El recuento:

**Tabla 5 — Coordinación de firma por lista: los coeficientes $\lambda_c$ de la Tabla 2, reunidos.**

| Conglomerado | $\hat\lambda_c$ | OR |
|:---|:-:|:-:|
| Escaños Reservados PPOO | $1.43$ | 4.2 |
| Otras listas locales | $1.33$ | 3.8 |
| Lista del Pueblo | $1.07$ | 2.9 |
| Lista del Apruebo | $1.05$ | 2.9 |
| Vamos por Chile | $0.94$ | 2.6 |
| Apruebo Dignidad | $0.93$ | 2.5 |

Todos positivos y de magnitud comparable (odds entre 2.5 y 4.2), con los escaños reservados y las listas locales en la parte alta: la lista ad hoc por excelencia (Lista del Pueblo) coordinó firmas igual que los pactos de partidos tradicionales.

Para la segunda — votar juntos — usamos el índice de Rice, que conviene explicar con calma.

Para una lista $\ell$ y una votación $v$, sean $Y_{\ell v}$ los miembros de la lista que votaron a favor y $N_{\ell v}$ los que votaron en contra. El índice de Rice es

$$R_{\ell v} = \frac{|Y_{\ell v} - N_{\ell v}|}{Y_{\ell v} + N_{\ell v}}.$$

La intuición: si la lista vota en bloque (todos sí o todos no), el numerador iguala al denominador y $R = 1$; si se parte por la mitad, $R = 0$. Se computa sobre las 4.707 votaciones nominales del Pleno (jul-2021 a jun-2022), contando solo votos sí/no (abstenciones y ausencias fuera) y solo cuando al menos 5 miembros de la lista votaron. Promediando sobre votaciones, $\bar R_\ell$ mide cuán "en bloque" vota una lista. Pero un $\bar R$ alto no prueba disciplina: gente que piensa parecido vota parecido sin que nadie la discipline. Por eso el benchmark: para cada lista construimos 500 pseudo-listas — grupos ficticios del mismo tamaño, sorteados entre convencionales de ideología similar a la de la lista real — y preguntamos si la lista real vota más unida que sus dobles ficticios. El "premio de disciplina" es la diferencia.

**Tabla 6 — Cohesión de voto: índice de Rice real contra pseudo-listas emparejadas por ideología.**

| Lista | $\bar R$ real | $\bar R$ pseudo | Premio | $p$ |
|:---|:-:|:-:|:-:|:-:|
| Vamos por Chile | 0.855 | 0.833 | $+0.023$ | 0.32 |
| Apruebo Dignidad | 0.816 | 0.808 | $+0.008$ | 0.32 |
| Lista del Apruebo | 0.713 | 0.740 | $-0.027$ | 0.91 |
| Lista del Pueblo | 0.873 | 0.858 | $+0.015$ | 0.10 |
| Escaños Reservados PPOO | 0.875 | 0.859 | $+0.015$ | 0.16 |

Ninguna lista tiene premio. Pero antes de concluir "no hubo disciplina", hay que confesar un problema — y esta es la explicación para la abuela. Imagina que quieres saber si los hinchas de un club van al estadio porque aman al club o porque sus amigos van. El problema: conociste quiénes son hinchas *mirando quién va al estadio*. Con ese dato no puedes separar amor y amistad — están pegados en la misma observación. Aquí pasa igual: la "ideología" de cada convencional la medimos con sus votos, y si una lista disciplinó los votos desde el día uno, esa disciplina quedó *dentro* de lo que llamamos ideología. Las pseudo-listas emparejadas por ideología llevan la disciplina escondida adentro, y el premio sale cero por construcción parcial. Este problema tiene nombre en la literatura (Krehbiel: ¿partidos o preferencias?) y no tiene solución con votos solamente. La conclusión honesta es: ninguna lista vota más unida *de lo que su alineamiento estable ya implica*. Lo que sí es limpio es el contraste con la sección anterior: en la conducta de *firma* — que no entra en la medición de ideología — las listas sí coordinan, todas y en magnitud similar. La Figura 9 agrega la dinámica: la Lista del Pueblo se desploma en dic-2021/ene-2022, su fragmentación documentada, y se recompone después.

![Figura 9. Cohesión de voto (Rice mensual) por lista.](../results/figures/rice_cohesion_monthly.pdf){width=100%}

## 3.3 ¿Afines o conocidos? El modelo de eventos (RHEM)

El logit condicional mira cada iniciativa como si fuera la primera de la historia. Pero las iniciativas ocurrieron en orden — tenemos la fecha de cada una — y el orden permite hacer la pregunta que ninguna foto responde: cuando dos personas firman juntas, ¿es porque se parecen, o porque ya habían firmado juntas antes? Parecerse y conocerse suelen venir juntos, y solo un modelo con tiempo puede separarlos.

La idea del modelo de hipereventos relacionales (RHEM), contada primero sin fórmulas. La historia de la Convención es una película de 947 escenas; en cada escena, una coalición concreta aparece firmando una iniciativa. Para cada escena preguntamos: de todas las coaliciones de ese mismo tamaño que podrían haberse formado ese día, ¿por qué exactamente esta? Y respondemos comparando la coalición real con 50 coaliciones ficticias del mismo tamaño (25 sorteadas entre los 154 convencionales y 25 entre los miembros de la comisión del texto, para que la comparación sea exigente). El modelo aprende qué características separan las coaliciones reales de las ficticias. Algunas características son de composición — las mismas del logit condicional: compacidad ideológica, misma lista, mismo distrito. La novedad son las características de historia: cuánto habían firmado antes, hasta el día anterior, los miembros de la coalición candidata.

Las variables de historia se llaman repetición de subconjuntos ($sub.rep$) y se entienden mejor con un ejemplo. Tomemos la coalición candidata {Ana, Berta, Carlos} evaluada el 10 de enero:

- $sub.rep^{(1)}$ (actividad): de los tres, ¿cuántas iniciativas había firmado cada uno antes del 10 de enero? Se promedia. Mide si la coalición está hecha de firmantes activos.
- $sub.rep^{(2)}$ (familiaridad de pares): para cada par — Ana-Berta, Ana-Carlos, Berta-Carlos — ¿en cuántas iniciativas anteriores aparecieron *juntos*? Se promedia sobre los tres pares. Mide si la coalición está hecha de duplas que ya trabajaron juntas.
- $sub.rep^{(3)}$ (familiaridad de tríos): ¿en cuántas iniciativas anteriores aparecieron los tres *a la vez*? Mide si la coalición recicla equipos completos.

Formalmente, si $deg(t, h')$ cuenta los eventos anteriores a $t$ que contienen al subconjunto $h'$, entonces para una coalición candidata $h$:

$$sub.rep^{(p)}(t, h) = \binom{|h|}{p}^{-1} \sum_{h' \subseteq h,\ |h'| = p} deg(t, h'),$$

donde $\binom{|h|}{p}$ es el número de subconjuntos de tamaño $p$ que tiene $h$ (con eso la suma se vuelve promedio). Cada estadística se calcula en dos versiones de memoria: infinita (todo el pasado pesa igual) y con semivida de 15 días (un evento de hace dos semanas pesa la mitad: cada evento pasado se pondera por $w(\Delta) = e^{-\Delta \ln 2 / 15}$, con $\Delta$ los días transcurridos; una semivida de 30 días daba resultados casi indistinguibles de la memoria infinita, así que la robustez usa la memoria corta, que es la exigente).

El modelo de regresión efectivamente estimado es, de nuevo, un logit condicional — pero ahora el estrato es el evento fechado, el "menú" son la coalición real y sus 50 controles, y las covariables incluyen la historia:

$$P\big(h_e \text{ real} \,\big|\, \text{estrato } e\big) = \frac{\exp\big(\theta^\top s(t_e, h_e)\big)}{\sum_{h \in \{h_e\} \cup \text{controles}_e} \exp\big(\theta^\top s(t_e, h)\big)},$$

con las mismas covariables de composición del logit condicional (para que las tablas se lean en paralelo) más las tres estadísticas de historia: $s(t,h)$ reúne la dispersión ideológica de la coalición en cada dimensión (la distancia promedio entre sus pares), la proporción de pares de la misma lista, del mismo distrito/pueblo, ambos abogados, ambos con experiencia, ambos mujeres, la dispersión de grado académico y de edad, la proporción de miembros de la comisión del texto, y $sub.rep^{(1,2,3)}$. Todas las covariables se estandarizan (media 0, desviación 1), así que cada coeficiente responde: si esta característica sube una desviación estándar, ¿cuánto más "real" parece la coalición? La estimación se repite con 10 sorteos independientes de controles; la tabla reporta el promedio (los coeficientes apenas se mueven entre sorteos) y la mediana de los $p$, con los mismos bloques que la tabla de 3.1:

Como estadística de historia, el modelo principal usa solo $sub.rep^{(2)}$: el par es la unidad mínima de una relación ($sub.rep^{(1)}$ mide actividad individual, no relación, y $sub.rep^{(3)}$ recicla la información de los pares), y el párrafo siguiente muestra qué pasa cuando entran las tres a la vez.

**Tabla 7 — RHEM sobre las 947 iniciativas fechadas (especificación principal, $sub.rep^{(2)}$).**

```{=latex}
\begin{center}\small
\begin{tabular}{lcccc}
\toprule
Variable & Memoria infinita & $p$ & Semivida 15 días & $p$ \\
\midrule
\multicolumn{5}{l}{\textbf{\textit{--- Controles: estructura y posiciones formadas en la Convención}}}\\
Prop. de la comisión del texto (\ddag) & $+0.07$ & $0.75$ & $+0.16$ & $0.47$ \\
Dispersión ideológica $\theta_1$ & $-2.66$ & $3\times10^{-39}$ & $-2.60$ & $2\times10^{-37}$ \\
Dispersión ideológica $\theta_2$ & $-0.33$ & $0.042$ & $-0.37$ & $0.026$ \\
\multicolumn{5}{l}{\textbf{\textit{--- Listas electorales (pre-Convención)}}}\\
Prop. pares misma lista & $+0.92$ & $3\times10^{-8}$ & $+1.05$ & $2\times10^{-9}$ \\
\multicolumn{5}{l}{\textbf{\textit{--- Territorio (pre-Convención)}}}\\
Prop. pares mismo distrito/pueblo & $+0.59$ & $5\times10^{-8}$ & $+0.59$ & $3\times10^{-8}$ \\
\multicolumn{5}{l}{\textbf{\textit{--- Perfil pre-Convención}}}\\
Prop. pares ambos abogados & $+0.04$ & $0.44$ & $+0.04$ & $0.53$ \\
Prop. pares ambos con experiencia & $+0.25$ & $0.25$ & $+0.30$ & $0.16$ \\
Dispersión de grado académico & $+0.36$ & $0.026$ & $+0.38$ & $0.024$ \\
Dispersión de edad (décadas) & $-0.17$ & $0.30$ & $-0.21$ & $0.19$ \\
Prop. pares ambas mujeres & $-0.11$ & $0.38$ & $-0.06$ & $0.63$ \\
\multicolumn{5}{l}{\textbf{\textit{--- Historia de co-firma (lo nuevo del RHEM)}}}\\
$sub.rep^{(2)}$ --- familiaridad de pares & $+2.11$ & $1\times10^{-20}$ & $+2.07$ & $2\times10^{-20}$ \\
\midrule
\multicolumn{5}{l}{Log-verosimilitud (re-muestreo 1) = $-110.1$ / $-111.8$; \quad AIC = $242$ / $246$}\\
\bottomrule
\end{tabular}
\end{center}
```

(‡) No interpretable: la mitad de los controles se sortea dentro de la comisión, así que este contraste queda absorbido por el diseño; el efecto comisión ya está medido en 3.1.

¿Y las otras dos estadísticas de historia? Las tres son casi la misma variable con distinto zoom (correlación 0.69 entre actividad y pares, 0.82 entre pares y tríos: la gente activa acumula pares familiares, y los pares familiares componen tríos). Ajustadas de a una, las tres son positivas y de tamaño casi idéntico: actividad $+2.52$, pares $+2.57$, tríos $+2.65$ — pero la de pares es la que mejor ajusta sola (log-verosimilitud $-111$ contra $-190$ y $-115$). Y en la robustez con las tres juntas, la de pares absorbe toda la señal ($+4.48$) mientras actividad ($-5.23$) y tríos ($-0.87$, n.s.) se vuelven negativas — el reparto engañoso típico entre variables casi colineales, no una paradoja. La lectura conjunta: lo que distingue a una coalición real es específicamente la familiaridad de sus pares; condicional en ella, "mucha actividad individual sin familiaridad mutua" es marca de coalición ficticia (así lucen los controles: firmantes seriales que no se conocen), y los tríos no agregan sobre los pares. En una frase: la Convención se tejió de a dos — se reclutaban duplas consolidadas, no equipos completos. Entre memorias, la infinita ajusta levemente mejor que la semivida de 15 días (log-verosimilitud $-110.1$ contra $-111.8$), y los coeficientes casi no se mueven: en la ventana de tres meses del proceso, el capital de co-firma no muestra señales de evaporarse ni siquiera a escala de dos semanas. Un detalle nuevo: la dispersión de grado académico entra *positiva* ($+0.36$, $p = 0.03$) — las coaliciones reales mezclan niveles educativos más que el azar, otra señal de que las credenciales no segregan (la dispersión de edad, en cambio, no distingue: $-0.17$, n.s.).

Qué agrega el RHEM sobre el logit condicional — la comparación en detalle. Los dos modelos usan los mismos eventos y la misma forma estadística; difieren en una sola cosa: el RHEM deja que el pasado entre a la ecuación. Eso tiene tres consecuencias. (i) El logit condicional es el RHEM del primer día: cuando nadie ha firmado con nadie, las estadísticas de historia valen cero para todos y el RHEM se reduce exactamente al logit de 3.1 — por eso no son rivales sino el mismo modelo en dos momentos, y por eso los coeficientes de composición del logit deben leerse como "la fuerza de los atributos cuando no hay historia que consultar" (los primeros momentos). (ii) La dinámica que el RHEM revela es acumulativa: cada co-firma de hoy se vuelve familiaridad mañana, y esa familiaridad es el predictor más fuerte de la próxima coalición — un mecanismo de rieles: los primeros encuentros (guiados por distrito, lista e ideología, como muestra el logit) crean los pares por los que después circula todo lo demás. (iii) La pregunta contrafactual cambia: el logit pregunta "¿a quién se parece el que firma?"; el RHEM pregunta "dado todo lo que ya pasó, ¿quién más podría haber firmado hoy?". Que la ideología ($-2.67$) sobreviva con toda su fuerza en la segunda pregunta es el hallazgo: la homofilia no era un espejismo de la historia acumulada. Y que lista y distrito también sobrevivan dice que la organización territorial y de etiqueta opera en cada coalición nueva, no solo en la primera.

Una cautela final: la "familiaridad" medida solo ve lo firmado desde noviembre de 2021. Amistades previas, militancias compartidas u otras afinidades estables que no observamos quedan dentro de $sub.rep^{(2)}$; por eso la llamamos persistencia relacional y no amistad. Una nota final: el corte por bloques de la Tabla 3 no se traslada directamente al RHEM — aquí la unidad no es un elector sino la coalición-evento, así que no existe "muestra del bloque"; las variantes que sí lo permitirían (interacciones con el bloque mayoritario de la coalición, o modelos separados según el bloque del autor principal) quedan anotadas como extensión.

## 3.4 Lo que no organiza la red: la profesión

La versión para la abuela. Uno esperaría que los abogados de la Convención se buscaran entre ellos para escribir juntos — al fin y al cabo, escribir una constitución es trabajo de abogados. Y si uno mira las iniciativas, efectivamente hay varias llenas de abogados. Pero mirar quién termina junto engaña: hay que preguntar quién *elige* a quién. Nuestros modelos hacen exactamente eso, y la respuesta es que un abogado, puesto frente a dos coaliciones idénticas donde una tiene más abogados, no prefiere la de los abogados (nulo en 3.1, nulo en 3.3). ¿Y entonces por qué se los ve juntos? Porque hay temas que son de abogados. Es el tema el que junta a los abogados, como un asado junta parrilleros: nadie eligió a sus amigos por saber hacer fuego, pero alrededor de la parrilla terminan los que saben. La experiencia política previa es el matiz: sí aparece en la elección de socios (3.1, odds 1.7), aunque no llega a marcar coaliciones reales una vez que la historia entra al modelo (3.3). La profesión, en cambio, no tejió la red.

La Figura 10 muestra la evidencia descriptiva. Cómo leerla: cada iniciativa tiene una "proporción de abogados" (si la firman 10 personas y 4 son abogados, vale 0.4). El panel (a) apila las 947 iniciativas en un histograma (barras azules) y lo compara con un mundo ficticio donde las mismas iniciativas hubieran sorteado a sus firmantes al azar entre los 154 (barras ámbar); las curvas suavizadas del color de cada histograma dibujan la forma de cada distribución, y las líneas punteadas verticales marcan sus medias. La distribución real es más ancha que la del azar por ambos lados — sobran iniciativas casi sin abogados y sobran iniciativas cargadas de abogados. Esa doble cola es la marca de la segregación temática. El panel (b) muestra la misma proporción separada por comisión, como cajas (la caja cubre la mitad central de las iniciativas de esa comisión; la línea es la mediana; el punto rojo, el promedio); la Figura 4 (sección 2) es su resumen en barras. Ahí se lee directamente el contraste clave: en Sistemas de Justicia — jueces, fiscales, control constitucional — las coaliciones firmantes promedian 47% de abogados, ocho puntos sobre la tasa global (y el 88% de los miembros de esa comisión son abogados: Tabla 1); en Derechos Fundamentales, Medio Ambiente y Conocimientos, promedian 27--33%, bajo la tasa global.

![Figura 10. (a) Proporción de abogados por iniciativa contra un sorteo aleatorio de firmantes; (b) por comisión.](../results/figures/lawyer_share_initiatives.pdf){width=100%}

## 3.5 La misma pregunta sin proyectar: el ERGM bipartito híbrido, por comisión y por bloque

Todos los modelos anteriores trabajan sobre la red *proyectada*: convertimos cada iniciativa en lazos entre pares de firmantes. Esa conversión tiene un costo conocido: una sola iniciativa de 16 firmantes fabrica 120 pares de una vez, así que un acto colectivo grande "pesa" mucho más que varios chicos, y parte de la estructura que vemos entre pares es un artefacto aritmético de los tamaños. La forma de mirar los datos sin ese artefacto es la red bipartita: dos tipos de nodos — los 154 convencionales y las iniciativas de la comisión — y un lazo convencional–iniciativa por cada firma. Nada se proyecta; cada firma cuenta una vez.

Sobre esa red estimamos un ERGM (exponential random graph model), que conviene explicar en una frase: es un modelo de probabilidad sobre la red completa, donde cada término es un *contador* de un patrón, y su coeficiente pregunta "¿este patrón aparece en la red real más (o menos) que en redes aleatorias comparables?" — positivo, el patrón sobra respecto del azar; negativo, falta. La versión que reportamos aquí es *híbrida*: combina la estructura completa del ERGM con la pregunta de heterogeneidad que naturalmente se le hace al logit condicional ("¿y esto es igual en todos los sectores políticos?"). La clave de la combinación es que, dentro de un ERGM, "separar por bloque" nunca es cortar la red — cortar mutila coaliciones y rompe el objeto modelado —, sino **multiplicar los contadores**: la red se modela entera, y las estadísticas se especializan por bloque. Los bloques son los mismos cinco del logit por bloques:

- **Derecha** (37): Vamos por Chile — la coalición de la derecha tradicional (RN, UDI, Evópoli).
- **Centro-izquierda** (28): Lista del Apruebo (los partidos de la ex-Concertación: PS, PPD, DC, PR y afines) más los Independientes No Neutrales (independientes de centroizquierda).
- **Izquierda** (51): Apruebo Dignidad (Frente Amplio + Partido Comunista) más la Lista del Pueblo (independientes de izquierda surgidos del estallido de 2019).
- **PPOO / escaños reservados** (17): los convencionales de los 17 escaños reservados para pueblos originarios (7 mapuche, 2 aymara y uno por cada otro pueblo reconocido), electos en padrones propios.
- **Others / Otras** (21): independientes electos por listas locales o regionales fuera de las coaliciones nacionales — listas distrito-específicas sin conglomerado nacional.

La agrupación en cinco bloques sigue la clasificación de Fábrega (2020). Los términos, en cuatro familias:

- **Base e ideología global**: *edges* (la propensión base a firmar), *miembro* (¿los miembros de la comisión firman más sus propias iniciativas?), y los *rangos por documento* (`b2covrange`) de $\theta_1$, $\theta_2$, edad y grado — cuán dispersos son los firmantes de cada texto en cada variable continua; negativo = los textos concentran firmantes parecidos.
- **La matriz de mezcla de bloques** (15 términos, `b2twostar`): para cada documento, cada par de co-firmantes cae en la celda de sus dos bloques (Derecha–Derecha, Derecha–PPOO, …). Es el censo completo de "quién firma con quién" a nivel de bloque, estimado dentro de la red — no partiéndola.
- **Los contadores de perfil por bloque** — la parte clogit del híbrido. Para cada atributo de perfil (abogado, experiencia, género, distrito), el contador clásico de homofilia ("pares de co-firmantes que comparten el estatus") se **particiona exactamente en seis**: los pares donde ambos miembros son del mismo bloque (cinco términos, uno por bloque) y los pares que cruzan bloques (un término). La suma de los seis reproduce el término global de la especificación anterior; la partición deja ver dónde vive cada homofilia.
- **Disciplina ideológica interna** (5 términos): el *rango de $\theta_1$ del contingente del propio bloque* por documento — cuando alguien se suma a un texto donde ya hay gente de su bloque, ¿estira el rango ideológico de esa delegación o entra dentro del rango que ya cubría? Negativo = los contingentes se mantienen compactos.
- Y los dos términos **estructurales** de siempre. `gwb1degree` pregunta si hay *firmadores seriales* (¿la distribución de firmas por persona está más concentrada de lo que los atributos predicen?; la ponderación geométrica evita que los mega-firmantes dominen el término). `gwdsp` pregunta si las *parejas se repiten*: para cada par de convencionales cuenta los documentos que ambos firmaron (y para cada par de documentos, los firmantes que comparten), premiando menos cada repetición adicional.

En forma completa: sea $y$ la red bipartita de la comisión ($y_{ia} = 1$ si el convencional $i$ firmó la iniciativa $a$; $i = 1,\dots,154$, $a = 1,\dots,n_2$). El modelo es

$$\Pr(Y = y) \;=\; \frac{\exp\big(\theta^\top s(y)\big)}{\kappa(\theta)}, \qquad \kappa(\theta) = \sum_{y' \in \mathcal{Y}} \exp\big(\theta^\top s(y')\big),$$

donde $\kappa(\theta)$ suma sobre todas las redes bipartitas posibles y $s(y)$ es el vector de estadísticas — los contadores. Con $b_i \in \{$Derecha, Centro-izq, Izquierda, PPOO, Otras$\}$ el bloque de $i$, $m_i$ el indicador de membresía en la comisión, $x_i$ un atributo de perfil y $v_i$ una variable continua, los componentes de $s(y)$ son:

$$s_{\text{edges}} = \sum_{i,a} y_{ia}; \qquad s_{\text{miembro}} = \sum_{i,a} y_{ia}\, m_i; \qquad s_{\text{rango}}(v) = \sum_{a} \Big(\max_{i:\,y_{ia}=1} v_i - \min_{i:\,y_{ia}=1} v_i\Big)$$

(cuatro rangos globales: $\theta_1$, $\theta_2$, edad, grado);

$$s_{\text{mezcla}}^{(g,h)} = \sum_{a} \sum_{i<j} y_{ia}\, y_{ja}\, \mathbf 1\{b_i, b_j\} {=} \{g, h\} \qquad \text{(15 celdas, pares no ordenados de bloques)};$$

$$s_{\text{perfil}}^{(X,\, g)} = \sum_{a} \sum_{i<j} y_{ia}\, y_{ja}\, \mathbf 1[x_i = x_j]\, \mathbf 1[b_i = b_j = g], \qquad s_{\text{perfil}}^{(X,\, \text{cross})} = \sum_{a} \sum_{i<j} y_{ia}\, y_{ja}\, \mathbf 1[x_i = x_j]\, \mathbf 1[b_i \neq b_j]$$

(para cada $X \in \{$abogado, experiencia, género, distrito$\}$: cinco contadores dentro-de-bloque más el complemento entre-bloques; su suma reproduce exactamente el contador global de homofilia de la especificación anterior);

$$s_{\text{disciplina}}^{(g)} = \sum_{a} \Big(\max_{i:\,y_{ia}=1,\, b_i=g} \theta_{1i} - \min_{i:\,y_{ia}=1,\, b_i=g} \theta_{1i}\Big) \qquad \text{(el rango del contingente del bloque } g\text{, cero si tiene} < 2 \text{ firmantes)};$$

y los dos términos geométricamente ponderados con decaimiento fijo $\alpha = 0.5$:

$$s_{\text{gwb1deg}} = e^{\alpha} \sum_{k=1}^{n_2} \Big(1 - (1 - e^{-\alpha})^{k}\Big)\, D_k(y), \qquad s_{\text{gwdsp}} = e^{\alpha} \sum_{k \geq 1} \Big(1 - (1 - e^{-\alpha})^{k}\Big)\, P_k(y),$$

donde $D_k(y)$ es el número de convencionales con exactamente $k$ firmas y $P_k(y)$ el número de díadas (de cualquier tipo) con exactamente $k$ socios compartidos — pares de personas con $k$ documentos en común y pares de documentos con $k$ firmantes en común. La ponderación $1 - (1-e^{-\alpha})^k$ crece con retornos decrecientes: la firma (o el socio compartido) número 30 aporta casi nada más que el número 10, que es lo que evita la degeneración de los contadores crudos.

Cómo leer un coeficiente, con tres ejemplos concretos. Todos comparten la misma gramática, heredada de la estimación condicional: *cuánto cambia la log-odds de que una persona firme un documento, por cada firmante ya presente que forma con ella el patrón del término*. (1) Celda de mezcla Derecha $\times$ Derecha $= +0.06$ (las 15 celdas viven en el modelo y se reportan en el CSV): para una persona de derecha, cada firmante de derecha ya presente en el documento sube su log-odds de sumarse en $0.06$ — nada, una vez controlado lo demás. (2) Distrito — dentro de Derecha $= +1.00$: si además ese firmante de derecha ya presente *comparte su distrito*, la log-odds sube $1.00$ adicional — el territorio organiza a la derecha por dentro. (3) Rango $\theta_1$ del contingente — Izquierda $= -3.7$: por cada unidad que la entrada de una persona de izquierda *estiraría* el rango ideológico del contingente de izquierda ya presente, su log-odds de entrar cae $3.7$ — las delegaciones de izquierda se arman compactas.

¿Por qué siete modelos y no uno? La razón sustantiva de siempre: la comisión es el mayor confundidor de composición (la sección 3.4 mostró que los temas arman las coaliciones), y estimar dentro de cada comisión es condicionar por ese confundidor por diseño — en un modelo único de las 947 iniciativas, con un solo intercepto, las diferencias de composición *entre* comisiones contaminan la homofilia *dentro* de cada una (lo verificamos: el modelo agregado invierte los signos, la paradoja de Simpson de manual). La estimación: la MCMC completa resultó computacionalmente infactible en estas redes (documentado); usamos máxima pseudo-verosimilitud (MPLE), que convierte el ERGM en una logística sobre *estadísticas de cambio* — cada par (documento, individuo) es una fila; cada término, una columna. Esa lectura no es una metáfora sino la implementación literal: los contadores por bloque se construyen como columnas de esa logística, y la maquinaria queda certificada reproduciendo los coeficientes de `ergm` hasta $10^{-11}$ en la especificación base. Las celdas sin pares observados (p. ej., Derecha–PPOO en C3: ni un solo par en 51 iniciativas) tienen coeficiente $-\infty$ y se reportan como "---"; igual que hace `ergm`, sus díadas quedan excluidas al estimar el resto. Los errores estándar son por *bootstrap de iniciativas* (B = 500 por comisión: re-sortear las iniciativas con reemplazo, reconstruir la red, re-estimar todo), que corrigen el optimismo de los EE logísticos ingenuos. Los siete modelos completos ($^{+}$ $p<.1$, $^{*}$ $p<.05$, $^{**}$ $p<.01$, $^{***}$ $p<.001$; EE completos en `M1_bipartite_hybrid_boot.csv`):

**Tabla 8 — ERGM bipartito híbrido por comisión, vista compacta: perfil particionado por bloque del par, disciplina ideológica interna, y controles. MPLE certificado con EE por bootstrap de iniciativas (B = 500). Cada modelo incluye además las 15 celdas de la matriz de mezcla de bloques (coeficientes completos en `M1_bipartite_hybrid_boot.csv`). "VACÍA" = par nunca observado en esa comisión (coeficiente $-\infty$); entre corchetes, celdas casi vacías (cuasi-separación) que se leen como "sin información".**

| Término | C1 | C2 | C3 | C4 | C5 | C6 | C7 |
|:---|:-:|:-:|:-:|:-:|:-:|:-:|:-:|
| ***— Abogado (mismo estatus, según el bloque del par)*** | | | | | | | |
| Centro-izq | $+0.11$ | $+0.11$ | $+0.13$ | $-0.03$ | $+0.15^{*}$ | $-0.26$ | $-0.00$ |
| Derecha | $-0.11$ | $-0.15^{**}$ | $-0.01$ | $+0.01$ | $+0.10$ | $+0.13^{*}$ | $-0.06$ |
| Izquierda | $-0.07$ | $+0.06$ | $+0.02$ | $+0.06^{+}$ | $+0.00$ | $+0.11^{*}$ | $-0.07$ |
| Otras (locales) | $+0.12$ | $-0.11$ | $-0.09$ | $+0.09^{+}$ | $-0.00$ | $-0.13$ | $-0.15$ |
| PPOO | $+0.06$ | $+0.24$ | $+0.10$ | $-0.26^{+}$ | $+0.20^{*}$ | $-0.21$ | $-0.04$ |
| Entre bloques | $+0.06$ | $-0.08^{*}$ | $+0.02$ | $+0.04^{*}$ | $-0.05^{+}$ | $+0.07^{+}$ | $+0.06^{+}$ |
| ***— Experiencia (mismo estatus)*** | | | | | | | |
| Centro-izq | $+0.11$ | $-0.03$ | $+0.09$ | $+0.09^{**}$ | $-0.09$ | $-0.01$ | $+0.12$ |
| Derecha | $-0.13$ | $-0.14$ | $-0.03$ | $+0.05$ | $-0.14$ | $+0.00$ | $-0.11$ |
| Izquierda | $+0.12^{+}$ | $+0.13^{*}$ | $+0.09$ | $+0.11^{**}$ | $+0.04^{+}$ | $+0.06$ | $+0.00$ |
| Otras (locales) | $-0.25$ | $-0.26$ | $[+11.1^{***}]$ | $+0.05$ | $[+8.1^{***}]$ | $-0.20$ | $-0.30$ |
| PPOO | $+0.06$ | $+0.00$ | $-0.08$ | $-0.05$ | $-0.11$ | $-0.10$ | $-0.05$ |
| Entre bloques | $+0.04$ | $+0.06^{+}$ | $+0.03$ | $+0.06^{**}$ | $+0.04^{*}$ | $+0.04$ | $+0.04$ |
| ***— Género (mismo)*** | | | | | | | |
| Centro-izq | $-0.08$ | $-0.10$ | $-0.07$ | $+0.00$ | $+0.02$ | $-0.02$ | $+0.05$ |
| Derecha | $+0.14^{*}$ | $+0.03$ | $+0.05$ | $-0.06$ | $+0.04$ | $-0.03$ | $+0.09$ |
| Izquierda | $-0.12$ | $-0.03$ | $-0.06$ | $-0.03$ | $-0.02$ | $-0.04$ | $-0.09$ |
| Otras (locales) | $-0.21$ | $-0.26$ | $-0.61$ | $-0.20^{**}$ | $-0.38^{*}$ | $+0.19$ | $-0.37$ |
| PPOO | $-0.11$ | $-0.50$ | $-1.77$ | $-0.60^{**}$ | $-1.64^{***}$ | $+0.04$ | $-0.26$ |
| Entre bloques | $+0.04$ | $+0.12^{**}$ | $+0.20^{*}$ | $+0.13^{***}$ | $+0.12^{***}$ | $+0.08^{+}$ | $+0.11^{*}$ |
| ***— Distrito (mismo)*** | | | | | | | |
| Centro-izq | $-0.09$ | $-0.80$ | $-0.48$ | $+0.73^{*}$ | $+0.18$ | $-0.74$ | $+0.30$ |
| Derecha | $+1.00^{***}$ | $+1.36^{***}$ | $+0.42$ | $+0.41^{***}$ | $+0.08$ | $+0.23$ | $+0.88^{*}$ |
| Izquierda | $-0.64^{*}$ | $-0.48^{*}$ | $+0.45$ | $-0.45^{***}$ | $-0.29$ | $-0.45^{*}$ | $-0.04$ |
| Otras (locales) | $+1.98^{+}$ | VACÍA | $-1.92^{**}$ | VACÍA | $-0.29$ | $+0.26$ | VACÍA |
| PPOO | $-0.07$ | $+0.13$ | $-0.03$ | $-0.27^{+}$ | $+0.30$ | $-0.03$ | $+0.19$ |
| Entre bloques | $+0.54^{***}$ | $+0.28^{*}$ | $+0.67^{**}$ | $+0.39^{***}$ | $+0.47^{***}$ | $+0.34^{*}$ | $+0.46^{**}$ |
| ***— Rango $\theta_1$ del contingente del bloque (por documento)*** | | | | | | | |
| Centro-izq | $-1.76$ | $+0.23$ | $+0.23$ | $+0.16$ | $-2.07$ | $+3.35^{+}$ | $-1.54$ |
| Derecha | $+0.20$ | $-0.30$ | $-5.29$ | $-5.33^{*}$ | $-6.92$ | $-0.45$ | $-3.03$ |
| Izquierda | $-1.21$ | $-1.16$ | $-2.75$ | $-3.70^{***}$ | $-3.81^{***}$ | $+0.40$ | $-1.80$ |
| Otras (locales) | $-4.82$ | $-2.71^{+}$ | $+0.55$ | $-2.03^{**}$ | $-2.81^{***}$ | $-4.73^{*}$ | $-0.92$ |
| PPOO | $-0.87$ | $+0.94$ | $+3.26$ | $-1.40$ | $-5.43^{+}$ | $+0.15$ | $+0.93$ |
| ***— Controles y estructura*** | | | | | | | |
| Edges (base) | $+0.11$ | $-0.25$ | $-0.19$ | $+0.64^{***}$ | $+0.70^{**}$ | $-0.28$ | $-0.68$ |
| Miembro de la comisión | $+0.79^{**}$ | $+1.72^{***}$ | $+0.83^{***}$ | $+1.06^{***}$ | $+1.58^{***}$ | $+1.98^{***}$ | $+2.20^{***}$ |
| Rango de $\theta_1$ por documento (global) | $-1.83^{*}$ | $-3.19^{***}$ | $-3.85$ | $-2.77^{***}$ | $-0.09$ | $-3.15^{**}$ | $-2.24^{**}$ |
| Rango de $\theta_2$ por documento | $-1.93^{**}$ | $-1.47^{*}$ | $-1.08$ | $-2.35^{***}$ | $-2.02^{***}$ | $-1.27^{+}$ | $-0.71$ |
| Rango de edad por documento (décadas) | $-0.29$ | $+0.08$ | $-0.46$ | $+0.06$ | $-0.57^{**}$ | $-0.02$ | $+0.01$ |
| Rango de grado por documento | $-0.09$ | $-0.57^{**}$ | $-0.23$ | $-0.05$ | $-0.38^{*}$ | $-0.27$ | $+0.04$ |
| Firmadores seriales (`gwb1degree`) | $-0.42$ | $-1.19^{**}$ | $-0.10$ | $-6.94^{+}$ | $-1.89^{***}$ | $+1.22^{*}$ | $-0.39$ |
| Parejas repetidas (`gwdsp`) | $-0.47^{***}$ | $-0.31^{***}$ | $-0.43^{***}$ | $-0.16^{***}$ | $-0.23^{***}$ | $-0.38^{***}$ | $-0.25^{***}$ |

Cómo leer el conjunto. Primero, los controles se comportan como en todas las especificaciones anteriores: la pertenencia multiplica la firma en las siete comisiones ($+0.79$ a $+2.20$), la ideología global opera continua en ambas dimensiones (rangos negativos por documento), y las *parejas repetidas* siguen faltando en las siete ($-0.16$ a $-0.47$) — sobre esa firma estructural volvemos abajo. Segundo, la matriz de mezcla: con los contadores de perfil dentro del modelo, el cierre de bloque "a secas" se modera respecto de la lectura sin partición (la especificación de mezcla pura, sin contadores de perfil, está en `M1_bipartite_nodemix_boot.csv`: allí la diagonal PPOO/Otras/Centro-izq es positiva en 5 de 7 y la derecha nula — la cohesión de la derecha *es* su compacidad ideológica); lo que la matriz conserva nítido aquí es la sub-mezcla con PPOO (celdas cruzadas negativas o nulas casi siempre) y la rareza conocida de C4, donde toda la estructura de bloques se apaga.

Tercero — el corazón del híbrido — la partición del perfil por bloque:

1. **El territorio es de la derecha por dentro, y un puente por fuera.** Compartir distrito organiza la co-firma *dentro* de la Derecha ($+0.41$ a $+1.36$, significativo en 4 de 7, positivo siempre) y la *des*-organiza dentro de la Izquierda ($-0.45$ a $-0.64$, negativo y significativo en 4): la izquierda organizada reparte sus firmas entre distritos — coordinación nacional, no territorial. Y la fila *entre bloques* es positiva y significativa en las siete ($+0.28$ a $+0.67$): el canal territorial vive sobre todo *cruzando* los bloques políticos. Es la conclusión del logit por bloques (sección 3.1), reproducida ahora neta de cierre de bloque, ideología continua en 2D y estructura. Y la composición territorial descarta la lectura mecánica ("la derecha estaba concentrada y no tenía donde elegir"): es al revés. La derecha es, en proporción, el bloque más repartido — 37 personas en 26 distritos, con una sola delegación de cuatro (el D11, el oriente de Santiago) y dos duplas en la Araucanía — y apenas 14 pares posibles de mismo distrito (0.38 por persona); la izquierda dobla candidatos en 15 distritos y dispone de 42 pares posibles (0.82 por persona, el triple). El contraste es de *uso*, no de oportunidad: la derecha explota intensamente sus pocas duplas territoriales — con el oriente de Santiago a la cabeza — y la izquierda, con el triple de cancha, las suprime.
2. **El nulo de los abogados, con resolución de bloque.** En *ningún* bloque compartir el título organiza la firma: señales sueltas, chicas y sin patrón (la más "fuerte": $-0.15$ dentro de la Derecha en C2). La pregunta "¿cuánto importa ser abogado según el sector?" tiene respuesta uniforme: en ninguno.
3. **La experiencia vive en la izquierda.** Pares experimentados de izquierda se agrupan ($+0.11$ a $+0.13$, significativo en C2 y C4, positivo en cinco comisiones) — en ningún otro bloque pasa. Chico pero consistente con el eco de experiencia del logit condicional.
4. **El género opera entre bloques, no dentro.** Dentro de los bloques el mismo-género es nulo o negativo — fuertemente negativo en PPOO ($-0.60$ a $-1.64$), casi seguro un reflejo institucional de sus candidaturas paritarias emparejadas — mientras que *entre* bloques es positivo, chico y consistente ($+0.08$ a $+0.20$, significativo en cinco): cuando la firma cruza el clivaje político, el género la ayuda a cruzar.
5. **Disciplina ideológica interna.** Donde es significativo, el rango del contingente propio es negativo — Izquierda en C4/C5 ($-3.7$/$-3.8$), Otras en tres comisiones, Derecha en C4 —: los bloques suman a sus documentos gente que *no estira* su rango. Las delegaciones se arman compactas, y la global ($\theta_1$ por documento) ya mostraba que el documento entero también.

Dos cautelas de lectura, dichas antes de que el lector las descubra. Los coeficientes explosivos (Experiencia — dentro de Otras en C3 y C5: $+11$, $+8$) son cuasi-separación en celdas minúsculas — el bloque Otras casi no tiene pares experimentados ahí — y deben leerse como "sin información", igual que las celdas "---". Y la partición reparte lo que antes era un solo número: los términos de mezcla y los contadores de perfil se reparten la señal que la especificación anterior concentraba en "misma lista" y las homofilias globales, así que las magnitudes no son comparables uno-a-uno con esa versión; la comparación válida es entre bloques dentro de esta misma tabla.

Y el bloque estructural, que no cambió con el híbrido — señal de robustez. Los *firmadores seriales* (`gwb1degree`) siguen heterogéneos (concentración residual fuerte en C4 y C5, lo contrario en C6): no hay un patrón universal de desigualdad más allá de los atributos. Las *parejas repetidas* (`gwdsp`) dan, otra vez, el resultado más nítido: negativo y significativo en las siete comisiones. El coeficiente negativo dice esto: tomada la red real de una comisión y comparada contra redes con la *misma* actividad por persona, la *misma* mezcla de bloques y las *mismas* homofilias de perfil, la red real tiene **menos parejas insistentes y menos documentos con paquetes de firmantes casi idénticos** de lo que esa referencia produciría. Traducido al proceso político: cuando se armaba una nueva iniciativa, no se re-usaba la coalición de la anterior — se re-armaba con pares frescos. Y la interpretación institucional es quizás la más elegante del bloque: es la firma estructural de la tabula rasa. En una legislatura con décadas de historia, las duplas de trabajo están atrincheradas — socios de comité de toda la vida, parejas de proyecto que se repiten congreso tras congreso — y un `gwdsp` positivo sería lo esperable. Aquí nadie se conocía con nadie: no existía el *stock* de sociedades heredadas, y el modelo lo detecta como ausencia de inercia relacional (aun cuando la familiaridad ya empezaba a operar en el margen, como muestra el RHEM ordenando la secuencia). ¿Contradice esto al RHEM (3.3), donde la familiaridad de pares es el mejor predictor? No — y el contraste es instructivo. El RHEM mira la *película*: compara cada coalición real contra coaliciones ficticias del mismo día, y encuentra que la familiaridad ordena la *secuencia* (quién arma el próximo equipo). El `gwdsp` mira la *foto final*: compara el stock total de repetición contra la referencia del propio modelo, y encuentra que ese stock no es excesivo. Ambas cosas son ciertas a la vez gracias a la regla 8--16: cada iniciativa obliga a coaliciones anchas, así que hasta las duplas más fieles llegan siempre acompañadas de pares nuevos — los mismos capitanes, con el equipo renovándose en cada partido.

La relación con 3.1 es de triangulación, no de redundancia — y con el híbrido, la triangulación es de a dos preguntas. El logit condicional pregunta por la *elección* frente a un menú concreto y, en su versión por bloques, por cómo decide cada sector; el ERGM híbrido pregunta por la *estructura agregada* de cada pool de documentos y, con sus contadores por bloque, por cómo se combinan los sectores dentro de las coaliciones reales. Que lista/bloque, ideología y territorio-condicionado organicen la firma en las dos vistas — y en la dinámica del RHEM — permite afirmar la homofilia como propiedad del proceso y no como artefacto de un modelo; y que la heterogeneidad por bloque (el territorio de la derecha, la experiencia de la izquierda, el género entre bloques) sobreviva el paso del menú a la red completa la afirma como propiedad de los *sectores*, no de la herramienta.

# 4. RQ2 — ¿Qué le hace la red a las personas?

## 4.1 Posiciones: la dinámica de la era de normas

¿La red mueve las posiciones? Esta sección responde usando *solo* el tramo del proceso donde las posiciones tenían espacio real para moverse: la **era de normas** (15-feb a 14-may-2022), cuando el Pleno votó contenido constitucional bajo la regla de 2/3. Tres decisiones de diseño, cada una con su motivo. Primera, la era: antes de febrero se votaba reglamento por mayoría simple — otra agenda, otro juego. Segunda, el termómetro: las posiciones $\theta_{i,t}$ se estiman de los votos, y mezclar dos regímenes de agenda diluye el movimiento fino; aquí todo usa el $\theta$ de **régimen homogéneo**, re-estimado exclusivamente con las votaciones de la era. Tercera — y es la novedad de esta versión final — la exposición tiene **cota temporal**: la exposición acumulada (toda la historia de co-firma desde noviembre) mezcla vínculos frescos con vínculos de hace meses en un solo número; si la influencia opera, opera a través de la colaboración *reciente*. (La ruta con exposición acumulada queda en el Anexo B; la ruta original completa, con el termómetro estándar y su nulo, en el Anexo A.)

La exposición con memoria acotada. Los pesos de la red decaen geométricamente sobre los *incrementos* de co-firma de cada onda:

$$w^{(m)}_{ij,t} = \sum_{s \leq t} \lambda_m^{\,t-s}\, \Delta w_{ij,s}, \qquad \lambda_m = 0.1^{1/m},$$

donde $m$ es la **memoria en ondas**: por construcción, el 90% del peso cae dentro de las últimas $m$ ondas. Con informes cada ~14 días (mediana de la era), $m=1$ recuerda unas dos semanas, $m=2$ un mes, $m=3$ seis semanas. La exposición es la posición media de los co-firmantes con esos pesos:

$$E^{(m)}_{i,t} = \frac{\sum_{j \neq i} w^{(m)}_{ij,t}\,\theta_{j,t}}{\sum_{j \neq i} w^{(m)}_{ij,t}},$$

y la familia de modelos es la misma escalera de efectos fijos:

$$\Delta\theta_{i,t} \;=\; \alpha_i \;+\; \mu_t \;+\; \beta\,\theta_{i,t-1} \;+\; \lambda\,E^{(m)}_{i,t-1} \;+\; \lambda_f\,\tilde E^{(m)}_{i,t+2} \;+\; \varepsilon_{it},$$

con $\alpha_i$ (efecto fijo por convencional: solo variación dentro de cada persona), $\mu_t$ (efecto fijo por fecha de onda: los shocks comunes de la era), $\beta$ (reversión a la media) y $\lambda$ como parámetro de interés.

**El reloj de las exposiciones merece su propio párrafo, porque es fácil equivocarse.** Las posiciones se estiman de los votos, así que con los votos emitidos en $t$ se calcula la posición — y por tanto la exposición — de $t{+}1$. Dos consecuencias. Hacia atrás: si queremos saber qué influyó en un convencional cuando decidió cómo votar en $t$, habría que usar al menos los votos de $t{-}1$ — es decir, la exposición medida en $t$; pero usar la exposición contemporánea como explicación es demasiado contraintuitivo (y quien no lo encuentre contraintuitivo dirá, con razón, "ándate uno más atrás"), así que usamos los votos de $t{-}2$: la **exposición medida en $t{-}1$**. Hacia adelante: para que la "exposición futura" del test de falsificación sea genuinamente futura — no contaminada por votos contemporáneos al cambio que explicamos — no basta $t{+}1$ (construida con votos de $t$): hay que ir a $t{+}2$. (La raíz técnica es la misma en ambas puntas: el dynIRT es un suavizador de dos lados. Y no es precaución de papel: con la exposición contemporánea como regresor los coeficientes se disparan a valores mecánicamente contaminados.)

La *innovación* $\tilde E^{(m)}_{i,t+2}$ también es decaída: el promedio ponderado de las exposiciones futuras $E^{(m)}_{i,u}$ para $u \geq t{+}2$, con pesos $\lambda_m^{\,u-(t+2)}$ — el futuro *cercano* pesa más, el espejo exacto del decaimiento hacia atrás —, residualizado (within) sobre la exposición rezagada. Es el test del árbitro contra la selección: si lo que llamamos "influencia" fuera elegir co-firmantes hacia cuya posición ya me estoy moviendo, entonces *hacia dónde va* mi vecindario debería predecir mi cambio de hoy, y la exposición pasada debería morir al controlarla. La escalera, con memoria de un mes ($m = 2$):

**Tabla 9 — La familia de la era de normas con memoria acotada ($m = 2$ ondas $\approx$ un mes): básico, shocks comunes, y el test del árbitro (FE por convencional; EE cluster por convencional).**

| | M0 básico | M1 + FE fecha | M2 + innovación $t{+}2$ |
|:---|:-:|:-:|:-:|
| Posición rezagada $\theta_{i,t-1}$ ($\hat\beta$) | $-0.698^{***}$ (0.027) | $-0.701^{***}$ (0.028) | $-0.756^{***}$ (0.037) |
| Exposición decaída $\hat\lambda$ ($E^{(2)}_{i,t-1}$) | $+0.019^{***}$ (0.004) | $+0.017^{***}$ (0.004) | $\mathbf{+0.022^{***}}$ (0.006), $p=.0004$ |
| Innovación decaída $\hat\lambda_f$ | — | — | $-0.007$ (0.008), $p=.38$ |
| FE de fecha ($\mu_t$) | no | sí | sí |
| N (persona-onda) | 4.065 | 4.065 | 2.011 |
| $R^2$ within | 0.366 | 0.383 | 0.370 |

Cómo leer la secuencia. **M0** establece la asociación básica: dentro de cada persona, moverse sigue a la exposición reciente ($+0.019$, $p < 10^{-5}$) — cerrar en torno al 2% de la distancia al vecindario por onda. **M1** le quita la explicación más barata: no son los shocks comunes de la era — con efectos fijos de fecha el coeficiente casi no se mueve. **M2** es el test decisivo: la innovación estrictamente futura no predice nada ($-0.007$, $p = .38$) y la exposición pasada queda en pie, incluso algo más nítida ($+0.022$, $p = .0004$). La firma de la selección — el futuro "prediciendo" el presente — no aparece bajo el reloj estricto; el componente de influencia sí.

¿Y depende de cuánta memoria le demos a la exposición? No:

**Tabla 9b — Sensibilidad a la memoria: la misma escalera con $m = 1, 2, 3$ ondas.**

| | $m = 1$ ($\approx$ 2 semanas) | $m = 2$ ($\approx$ 1 mes) | $m = 3$ ($\approx$ 6 semanas) |
|:---|:-:|:-:|:-:|
| $\hat\lambda$ en M1 (+ FE fecha) | $+0.014^{***}$ (0.004) | $+0.017^{***}$ (0.004) | $+0.018^{***}$ (0.004) |
| $\hat\lambda$ en M2 (test del árbitro) | $+0.022^{***}$ (0.006) | $+0.022^{***}$ (0.006) | $+0.021^{***}$ (0.006) |
| Innovación en M2 | $-0.008$ ($p=.25$) | $-0.007$ ($p=.38$) | $-0.005$ ($p=.60$) |

Las tres memorias dicen lo mismo — nadie eligió $m$ mirando los resultados. Dos cautelas para cerrar. Primera, la de siempre: esto es un panel observacional con red elegida por los propios actores — la homofilia latente (elegir co-firmantes por afinidades no observadas que también predicen el movimiento) no es descartable por diseño en ningún estudio de este tipo, y por eso hablamos de un *componente de influencia* que sobrevive los tests disponibles, no de causalidad certificada. Segunda, la magnitud: $+0.02$ por onda es un acomodo — cerrar 2% de la distancia al vecindario entre informes —, no una conversión; la reversión a la media ($\hat\beta \approx -0.7$) sigue siendo, por lejos, la fuerza dominante del movimiento de posiciones.

## 4.2 Conducta: la defección viaja por la red

Las posiciones se acomodan poco; la conducta es otra historia. La intuición primero. Los bloques votan juntos — eso es la disciplina. Pero a veces alguien se sale del libreto. La pregunta: cuando alguien se sale, ¿se sale solo, o se sale acompañado de la gente con la que escribió iniciativas al comienzo? Y si acompañado — ¿es de verdad por esos lazos, o es casualidad de votaciones que dividen a todos?

Las definiciones. *Defección*: en la votación $v$, votar contra el voto mayoritario del propio bloque. *Exposición*: la fracción — ponderada por intensidad de co-firma $w_{ij}$ — de mis co-firmantes que defecciona *en esa misma votación*. El modelo final:

$$X_{iv} = \frac{\sum_{j \neq i} w_{ij}\, D_{jv}}{\sum_{j \neq i} w_{ij}}, \qquad
\Pr(D_{iv} = 1) = \Lambda\big(\eta_i + \mu_{b(i),v} + \phi\, X_{iv} + \gamma\, marg_{iv}\big),$$

y cada pieza tiene un trabajo que se puede contar en fácil. $\eta_i$ (efecto fijo por persona) absorbe a los díscolos de nacimiento: no comparamos rebeldes con disciplinados, sino a cada uno consigo mismo. $\mu_{b(i),v}$ (efecto fijo por **bloque × votación**) es el corazón del diseño: absorbe por completo "esta votación partió a este bloque" — la fuente mecánica de co-defección. Con él, $\phi$ compara a dos personas *del mismo bloque en la misma votación* — sometidas a exactamente la misma presión — y pregunta si la que tiene co-firmantes defeccionando defecciona más. $marg_{iv}$ es la *marginalidad*: la distancia de la posición de $i$ (dynIRT del período de la votación) a la mediana de su bloque — el periférico ideológico de un bloque rompe filas más, y hay que descontarlo para que $\phi$ no se lo apropie. Y $\phi$ es el parámetro de interés: **¿defecciono más cuando defeccionan los míos?**

**Tabla 10 — La escalera de la defección (era de normas; EE cluster por convencional).**

| | $\phi$ | (EE) | Nota | N |
|:---|:-:|:-:|:---|:-:|
| FE persona + votación | $+11.21^{***}$ | (0.53) | el número crudo | 374.047 |
| Benchmark de permutación | $+6.02$ | [p95: 6.08] | lo que produce la pura mecánica | — |
| FE persona + **bloque × votación** | $+8.82^{***}$ | (0.60) | la mecánica, absorbida en el modelo | 186.988 |
| **+ marginalidad (modelo final)** | $\mathbf{+8.75^{***}}$ | (0.61) | marginalidad: $+1.09^{***}$ (0.09) | 186.988 |

Cómo leer la escalera, fila por fila. La primera es el número crudo: enorme, pero sospechoso — si una votación parte a mi lista, mis co-firmantes y yo defeccionamos juntos *sin* transmisión alguna. La segunda fila mide exactamente esa sospecha con un contrafactual duro: en cada bloque × votación conservamos *cuántos* defeccionaron y barajamos *quiénes* — le pasamos las tarjetas de "rebelde" a miembros al azar del mismo bloque en la misma votación, 200 veces. Todo lo mecánico queda intacto (misma votación, mismo bloque, misma cantidad de rebeldes); lo único que se destruye es la conexión con la red. La mecánica sola produce $\phi = 6.0$. La tercera fila hace lo mismo por la vía paramétrica — el efecto fijo bloque × votación — y deja $\phi = 8.8$: comparando dentro del mismo bloque en la misma votación, los conectados a defectores defeccionan mucho más. Y la cuarta agrega la marginalidad: predice defección con fuerza ($+1.09$, el periférico del bloque rompe filas), pero **no le quita nada a $\phi$** ($8.82 \to 8.75$): el canal de red no es "los periféricos se agrupan". (La distancia al punto de corte de cada votación, probada como covariable adicional, queda redundante bajo estos efectos fijos.)

¿Y por quién viaja? Partiendo la exposición por el atributo del *receptor*: los novatos reciben más ($\phi = 12.2$) que los experimentados ($9.5$); y la partición por *emisor* (Anexo C) mostró lo mismo del otro lado — los experimentados transmiten menos de la mitad que los novatos. La co-defección viaja por pares novatos en ambas puntas del lazo: la mayoría nueva se mueve junta, la vieja guardia ni arrastra ni se deja arrastrar.

La cautela de cierre es la misma de la ruta original (Anexo C, con los modelos rezagados y la literatura): esto es clustering direccional de conducta por las líneas de la red, mucho más allá de lo mecánico; influencia es la lectura natural, homofilia fina la alternativa que no podemos descartar por diseño.

# 5. RQ3 — ¿Qué hace ganar?

## 5.1 RQ3a — El mecanismo: la supervivencia de cada artículo

Lo que sobrevive o muere no es el convencional sino el artículo. El modelo de mecanismo se estima entonces a nivel de artículo: 1.565 artículos génesis con coalición firmante de 2 a 16 personas (389 coaliciones distintas), desenlace binario $sobrevive_a = 1$ si el artículo llegó al borrador (idéntico o similar; ocurre en el 20.2% de los casos). El modelo de regresión estimado es un logit con efectos fijos de comisión:

$$\Pr(sobrevive_a = 1) = \Lambda\Big(\alpha_c + \gamma_1\, \big|\bar\theta_{1,S_a} - \theta_{1,(103)}\big| + \gamma_2\, sd(\theta_{1,S_a}) + \gamma_3\, |S_a| + \boldsymbol{\gamma_4}^\top C_{S_a} + \boldsymbol{\gamma_5}^\top H_{S_a}\Big),$$

donde $S_a$ es la coalición firmante del artículo $a$; $\bar\theta_{1,S_a}$ su posición media y $\theta_{1,(103)}$ el pívot de 2/3, de modo que el primer término es la distancia de la coalición al pívot (la teoría pivotal predice $\gamma_1 < 0$); $sd(\theta_{1,S_a})$ es la desviación estándar interna (¿coaliciones anchas sobreviven más?); $|S_a|$ el tamaño; $C_{S_a}$ el bloque de red de la coalición — betweenness media y constraint media de sus miembros, y densidad interna; y $H_{S_a}$ el bloque de capital humano — proporción de abogados, de experimentados, y grado académico medio. (El grado medio de red se excluye del modelo: es casi la misma variable que la constraint media — VIF cercano a 10 entre ambas — y con una basta; sin él, todos los VIF quedan bajo 4.)

La densidad interna merece su explicación de una línea: de todas las parejas que se pueden formar entre los firmantes de este artículo, ¿qué fracción ya había co-firmado junta en *otras* iniciativas? Densidad alta = la coalición es un equipo con historia; densidad baja = es un grupo de desconocidos ensamblado para la ocasión. Es la versión "por coalición" de la familiaridad de pares del RHEM (3.3).

Todos los predictores continuos están estandarizados (los coeficientes son comparables entre sí); errores agrupados por coalición; $\alpha_c$ son efectos fijos de las siete comisiones. Los tres modelos anidados, completos:

**Tabla 11 — M4: supervivencia de cada artículo hasta el borrador (logit, FE de comisión, EE por coalición).**

| Variable | (1) Pivotal | (2) + Red | (3) + Capital humano |
|:---|:-:|:-:|:-:|
| ***— Geometría ideológica de la coalición*** | | | |
| Distancia de la coalición al pívot | $-0.35$ ($p=.001$) | $-0.48$ ($p=.009$) | $-0.61$ ($p=.002$) |
| Heterogeneidad ideológica $sd(\theta_1)$ | $+0.27$ ($p=.008$) | $+0.46$ ($p=.001$) | $+0.53$ ($p<10^{-4}$) |
| Tamaño de la coalición | $+0.20$ ($p=.12$) | $+0.18$ ($p=.12$) | $+0.15$ ($p=.21$) |
| ***— Red de la coalición*** | | | |
| Betweenness media | | $-0.22$ ($p=.083$) | $-0.23$ ($p=.076$) |
| Constraint media | | $+0.01$ ($p=.97$) | $+0.26$ ($p=.28$) |
| Densidad interna (pares con historia) | | $+0.25$ ($p=.024$) | $+0.32$ ($p=.002$) |
| ***— Capital humano de la coalición*** | | | |
| Prop. abogados | | | $-0.09$ ($p=.58$) |
| Prop. con experiencia previa | | | $-0.16$ ($p=.44$) |
| Grado académico medio | | | $-0.06$ ($p=.67$) |
| AIC | 1393 | 1384 | 1386 |

(Con la variable dependiente continua — la similitud textual con el borrador, con los fracasos en cero — los signos y significancias se mantienen.)

La geometría manda: coaliciones lejanas al pívot mueren, y condicional a dónde está su centro, las coaliciones ideológicamente anchas sobreviven más. Del bloque de red, lo único que sobrevive con claridad es la densidad interna: los equipos con historia de co-firma previa ganan (las posiciones estructurales — betweenness marginal negativa, constraint nula — no distinguen nada claro una vez que la geometría está controlada). Y el capital humano no aparece: la proporción de abogados o de experimentados no predice nada — la pericia ni forma lazos (3.4) ni gana votaciones.

¿Heterogeneidad, o heterogeneidad dentro de la izquierda? Una objeción importante: el 87% de las coaliciones tiene posición media a la izquierda de cero (mediana $-0.58$) — la Convención *era* de izquierda. ¿El premio a la anchura será entonces solo dispersión dentro de la izquierda? Partimos las coaliciones en quintiles según su posición media (cinco grupos de igual tamaño, del más izquierdista al más centrado) y re-estimamos el modelo (2) dentro de cada tramo:

**Tabla 12 — M4 por quintiles de posición media de la coalición.**

| Tramo (posición media de la coalición) | Supervivencia | $sd(\theta_1)$ | $p$ |
|:---|:-:|:-:|:-:|
| Q1: izquierda ($\bar\theta_1 \in [-0.83, -0.73]$) | 7.3% | $+1.18$ | $0.050$ |
| Q2: izquierda moderada ($[-0.73, -0.67]$) | 14.0% | $+2.46$ | $0.001$ |
| Q3: centro-izquierda ($[-0.66, -0.50]$) | 34.1% | $+0.36$ | $0.49$ |
| Q4: centro ($[-0.50, -0.18]$) | 29.6% | $-0.09$ | $0.82$ |
| Q5: centro y derecha ($[-0.17, +0.81]$) | 15.4% | $+0.18$ | $0.72$ |

La respuesta es sí — y con los quintiles el mecanismo se ve con más resolución que nunca. Léase la tabla de arriba hacia abajo como un viaje desde la izquierda hacia el pívot. El premio a la anchura no es máximo en el extremo sino en el *segundo* escalón: en Q2 — la izquierda casi dura — una desviación estándar más de anchura ideológica es la diferencia entre la vida y la muerte ($+2.46$, el coeficiente más grande de todo M4), porque para una coalición anclada en $-0.7$ ensancharse significa literalmente estirar la mano hacia el convencional 103, y todavía le alcanza el brazo. En el extremo puro (Q1) el premio existe pero es menor y marginal ($+1.18$, $p = 0.050$): desde $-0.8$, ni estirándose se llega. Y desde Q3 en adelante el premio desaparece de golpe: esas coaliciones ya viven en la zona de la supervivencia alta (34% y 30%, contra 7% en Q1) y no necesitan ensancharse — están donde hay que estar. (Tomados juntos los tres quintiles de la izquierda, el premio promedio sigue positivo: $+0.63$, $p = 0.012$; el gradiente completo decae monótono desde Q2 hasta cero.) Los niveles brutos cuentan la misma historia por otro lado: la supervivencia sube de 7% a 34% al acercarse al pívot y vuelve a caer a 15% al pasarlo. La Figura 12 muestra dónde está exactamente el punto dulce, y no es *sobre* el pívot: es un poco a su izquierda. (La versión más fina de este chequeo — clasificar los artículos según *quiénes los votaron* en el Pleno — requiere un vínculo votación-artículo que los datos aún no tienen; queda anotada como extensión.)

La Figura 12 muestra esta geometría directamente, sin cortar en tramos: la tasa de supervivencia contra la posición media de la coalición, en bins de igual tamaño. El máximo (cerca del 45%) no está sobre el pívot sino algo a su izquierda ($\bar\theta_1 \approx -0.55$): subida empinada desde la izquierda dura hasta ese punto, descenso suave al acercarse al pívot y caída al cruzarlo. La interpretación encaja con la aritmética de la sala: en una Convención mayoritariamente de izquierda, la coalición óptima es la que está en el centro de masa de esa mayoría — lo bastante central para estirarse hasta el voto 103, sin despegarse del bloque que redacta. Las barandillas superiores de la figura marcan los cortes por quintiles y cuartiles de las medias de coalición — la Tabla 12 es esta curva leída por el primero de esos dos rieles.

![Figura 12. Tasa de supervivencia de los artículos según la posición media de su coalición firmante (bins de igual tamaño; el tamaño del punto es el n del bin). Las bandas sombreadas son los terciles de los puntos ideales de los 154 convencionales — y como $103 = 2/3 \times 154$, el corte entre T2 y T3 es *exactamente* el pívot $\theta_{(103)}$ — con la tasa de supervivencia de las coaliciones cuya media cae en cada banda; las barandillas rojas sobre el plano marcan los cortes por quintiles (fila superior) y cuartiles (fila inferior) de las medias de coalición; la línea roja discontinua es el pívot.](../results/figures/survival_by_position.pdf){width=100%}

## 5.2 RQ3b — La vista agregada: el éxito se comparte

A nivel de convencional, definimos el éxito de $i$ como su retención léxica media: $y_i = \frac{1}{|A_i|} \sum_{a \in A_i} sim(a)$, donde $A_i$ son los artículos que $i$ co-firmó y $sim(a)$ es la similitud textual (coseno TF-IDF) entre el texto génesis del artículo y su versión en el borrador — con $sim(a) = 0$ si el artículo murió. El éxito así medido está fuertemente correlacionado entre vecinos de red ($I$ de Moran 0.44, $p \approx 10^{-163}$), y el modelo que lo formaliza es el espacial de Durbin:

$$y = \rho\, W y + X\beta + W X \gamma + \varepsilon,$$

donde $W$ es la red de co-patrocinio normalizada por filas (cada fila suma 1: $W y$ es, para cada convencional, el éxito promedio de sus co-firmantes), $X$ son sus atributos, $WX$ los mismos atributos promediados sobre el vecindario, $\rho$ mide el acoplamiento entre mi éxito y el de mis vecinos, y la estimación es por máxima verosimilitud. Siguiendo el comentario metodológico obvio — alguien puede ser "exitoso" solo por firmar mucho — $X$ incluye el número total de iniciativas firmadas. La tabla completa del modelo con la distancia al pívot:

**Tabla 13 — Modelo espacial de Durbin del éxito por convencional (con distancia al pívot).**

| Variable | Directo ($\beta$) | $p$ | Vecindario ($\gamma$, lag) | $p$ |
|:---|:-:|:-:|:-:|:-:|
| ***— Actividad y posición en la red*** | | | | |
| N° de iniciativas firmadas | $-0.0001$ | 0.28 | $+0.0002$ | 0.78 |
| Grado (red) | $+0.0004$ | 0.30 | $+0.0052$ | 0.31 |
| Betweenness | $-0.0000$ | 0.98 | $-0.0020$ | 0.40 |
| ***— Posición ideológica*** | | | | |
| Voto revelado medio ($\theta$) | $+0.008$ | 0.33 | $+0.056$ | 0.11 |
| Desv. est. de $\theta$ | $-0.018$ | 0.42 | $+0.026$ | 0.85 |
| Distancia propia al pívot | $-0.002$ | 0.95 | $-0.265$ | 0.050 |
| Heterofilia del ego | $-0.024$ | 0.088 | $-0.255$ | 0.055 |
| ***— Credenciales y perfil*** | | | | |
| Abogado | $+0.011$ | 0.13 | $+0.193$ | 0.041 |
| Experiencia previa | $+0.019$ | 0.031 | $+0.170$ | 0.11 |
| Grado académico | $-0.003$ | 0.49 | $-0.154$ | 0.012 |
| Mujer | $+0.002$ | 0.78 | $+0.208$ | 0.075 |
| Edad | $-0.0002$ | 0.53 | $-0.0033$ | 0.40 |
| ***— Acoplamiento*** | | | | |
| $\rho$ | $0.891$ | $<10^{-15}$ | — | — |

Tres lecturas. Primera, el control de actividad responde la pregunta que lo motivó: firmar muchas iniciativas no hace más exitoso a nadie (coeficiente nulo) y las demás conclusiones no cambian al incluirlo. Segunda, el patrón general del estudio se repite: los atributos propios no predicen casi nada — la única excepción es la experiencia previa propia, positiva y chica ($+0.019$) —; los del vecindario pesan más, incluida la distancia al pívot, que solo importa en su versión "de la compañía" ($-0.27$) y no en la propia ($p = 0.95$). Tercera, $\rho = 0.89$: el éxito está acoplado entre co-firmantes incluso tras todos los controles. Parte de ese acoplamiento es composición — co-firmantes comparten artículos, y por tanto las propiedades de coalición de 5.1 —, por lo que leemos 5.1 como el mecanismo y esta sección como su sombra agregada (la dependencia sobrevive además con red binaria, con otra definición de lazo, con similitud semántica en vez de léxica, y con la retención condicional: $\rho$ entre 0.63 y 0.95 en todas las variantes). Nota sobre el lag de abogado ($+0.19$): a nivel de convencional, estar rodeado de abogados acompaña al éxito, pero el modelo de mecanismo (5.1) muestra que la proporción de abogados de la coalición no salva artículos — preferimos la lectura del nivel artículo, que es el diseño limpio.

¿Qué pasa si tomamos el modelo en serio y calculamos sus efectos completos? En un modelo espacial, el coeficiente crudo de una variable no es su efecto total: si mi éxito sube, el de mis vecinos sube ($\rho$), lo que vuelve a subir el mío — un eco infinito. La descomposición estándar (LeSage-Pace) separa el efecto *directo* (sobre mí, incluido mi propio eco), el *indirecto* (el derrame sobre los demás) y el *total*. Con solo 154 nodos podemos calcularla de forma exacta — el multiplicador $(I - \rho W)^{-1}$ completo, sin las aproximaciones que se vuelven inestables cuando $\rho$ se acerca a 1:

**Tabla 14 — SDM: descomposición exacta de impactos (modelo de la Tabla 13) y comparación con OLS.**

| Variable | $\beta$ OLS | Directo | Indirecto | Total |
|:---|:-:|:-:|:-:|:-:|
| ***— Actividad y posición en la red*** | | | | |
| N° de iniciativas firmadas | $-0.0004$ | $-0.0001$ | $+0.0009$ | $+0.0007$ |
| Grado (red) | $+0.0011$ | $+0.0010$ | $+0.051$ | $+0.052$ |
| Betweenness | $-0.0004$ | $-0.0002$ | $-0.018$ | $-0.018$ |
| ***— Posición ideológica*** | | | | |
| Voto revelado medio ($\theta$) | $+0.003$ | $+0.015$ | $+0.57$ | $+0.58$ |
| Desv. est. de $\theta$ | $+0.025$ | $-0.017$ | $+0.09$ | $+0.07$ |
| Distancia propia al pívot | $-0.093$ | $-0.030$ | $-2.41$ | $-2.44$ |
| Heterofilia del ego | $-0.011$ | $-0.053$ | $-2.50$ | $-2.56$ |
| ***— Credenciales y perfil*** | | | | |
| Abogado | $+0.010$ | $+0.032$ | $+1.83$ | $+1.86$ |
| Experiencia previa | $+0.013$ | $+0.038$ | $+1.68$ | $+1.72$ |
| Mujer | $+0.001$ | $+0.024$ | $+1.90$ | $+1.92$ |
| Edad | $-0.0004$ | $-0.0005$ | $-0.031$ | $-0.032$ |
| Grado académico | $+0.002$ | $-0.020$ | $-1.42$ | $-1.44$ |

La tabla enseña más por lo que revela del modelo que por sus números sueltos, y hay que leerla con tres claves. Primera: los efectos *directos* son chicos y del orden de los OLS — sobre uno mismo, nada mueve mucho. Segunda: los *totales* son enormes porque con $\rho = 0.89$ el multiplicador de equilibrio vale $1/(1-\rho) \approx 9$ — el modelo afirma, tomado literalmente, que convertir a alguien en abogado sumaría $+1.86$ de retención repartida por toda la sala, cuando el éxito individual promedio es $0.09$. Eso no es un efecto creíble: es el diagnóstico cuantitativo de por qué el acoplamiento $\rho$ debe leerse como asociación (composición más selección) y no como difusión causal — la advertencia que este mismo reporte hace desde 5.1. (La inferencia sobre los totales tampoco es utilizable en este régimen: en el Monte Carlo con la covarianza ML, los sorteos con $\rho \to 1$ disparan el multiplicador y los errores estándar explotan; por eso la tabla no trae $p$-values de totales, y la columna de "% de reducción vs OLS" que sugiere la comparación estándar pierde sentido — los porcentajes salen en decenas de miles.) Tercera clave, los dos contrafactuales que sí son tangibles: mover a un convencional de un vecindario de bajo éxito (percentil 10 de $Wy$) a uno de alto éxito (percentil 90) asocia $+0.078$ de retención — 1.3 desviaciones estándar del éxito, casi duplicar la media — y mover a *una sola* persona del P10 al P90 de una covariable produce efectos propios minúsculos (abogado: $+0.03$; distancia al pívot: $-0.03$) pero derrames agregados gigantes según el modelo ($+1.8$ y $-2.0$ sumados sobre la sala). El contraste entre lo propio (chico) y lo derramado (enorme) es la firma aritmética de $\rho \approx 0.9$.

La Figura 13 baja todo esto a la evidencia visual más simple: el éxito de cada convencional contra su posición del primer mes. El perfil replica a nivel individual lo que la Figura 12 mostró a nivel de coalición — máximo justo a la izquierda del pívot (y los individuos más exitosos son de listas locales, INN y Lista del Apruebo parados ahí), niveles moderados en la izquierda, y el piso plano en la derecha.

![Figura 13. Éxito individual (retención léxica media) según el punto ideal del primer mes, coloreado por conglomerado; línea = medias por bins de igual tamaño; vertical = pívot de 2/3.](../results/figures/success_by_ideology.pdf){width=100%}

La Figura 14 muestra la materia prima de este éxito en el tiempo: la similitud de los artículos de cada comisión con el borrador final, onda a onda — la convergencia gradual (y desigual entre comisiones) cuyo punto de llegada es el numerador del éxito $y_i$.

![Figura 14. Retención textual por comisión a lo largo de las ondas de indicaciones: similitud media de los artículos con el borrador final.](../results/figures/retention_dynamics_all_commissions.pdf){width=100%}

# 6. Síntesis

En una asamblea de extraños, la colaboración se organizó con lo que la gente traía puesto: el territorio (compartir distrito multiplica por casi doce las odds de firmar juntos), la etiqueta electoral (todas las listas coordinan patrocinio, las ad hoc igual que los pactos tradicionales — aunque ninguna compra unidad de voto más allá de su alineamiento), y la afinidad ideológica; no la profesión (los abogados no se eligen entre sí — los juntan los temas; la experiencia previa deja apenas un eco en la elección de socios que no llega a marcar coaliciones reales). Sobre esos primeros encuentros la red se rigidiza rápido: el mejor predictor de la próxima coalición es qué pares ya trabajaron juntos, y aun así la afinidad ideológica conserva fuerza propia — conocerse y parecerse operan a la vez. En la era de normas — el único tramo con dinámica real de posiciones — la exposición pasada predice el cambio de cada convencional ($+0.02$ por onda, robusto a efectos fijos de fecha y al reloj estricto de las exposiciones; la firma de la selección no sobrevive ese reloj — sección 4.1, con la ruta del termómetro estándar y su nulo global en el Anexo A), aunque la reversión a la media sigue dominando el movimiento; y la red además coordina la conducta en el margen: las rupturas de disciplina viajan por los lazos de co-firma, incluso entre comisiones distintas. Y cuando los textos llegan al Pleno, sobreviven los de coaliciones cercanas al pívot de 2/3, ideológicamente anchas — el ensancharse salva artículos precisamente a las coaliciones de izquierda, que necesitan estirarse hacia el 103 — y relacionalmente consolidadas; no los de coaliciones con más títulos. El capital que rindió fue territorial, posicional y relacional. Se colaboró por cercanía; se ganó por amplitud.

# 7. Limitaciones y trabajo en curso

1. Los puntos ideales se estiman de votos: la distinción entre ideología y disciplina estable (sección 3.2) es parcialmente circular. El error de medición de $\theta$ ya está cuantificado y propagado a M2 (bootstrap paramétrico; Anexo A: el nulo con termómetro estándar sobrevive, y el lag de la era de normas también — $z = 2.53$ con el EE total —; la propagación específica a la familia final de 4.1 queda pendiente); su propagación a los demás modelos que usan $\theta$ (formación, supervivencia) queda pendiente.
2. La familiaridad del modelo de eventos mezcla dependencia del estado con afinidades estables no observadas; la ventana es corta (tres meses), un 36% de los eventos cae el día del plazo (donde no existe orden intradiario) y 123 fechas están imputadas desde las notas del registro.
3. 46 iniciativas con más de 16 firmantes están excluidas mientras se auditan como duplicaciones transversales (quedan además 24 grupos de texto casi duplicado sin resolver en la fuente); 120 iniciativas utilizables no tienen comisión asignada en la plataforma (entran a la red agregada y al modelo de eventos, no a los análisis por comisión); 21 convencionales de listas locales esperan un crosswalk fino de conglomerado.
4. El ERGM bipartito (Tabla 8) se estima por MPLE con EE por bootstrap de iniciativas — el MCMC completo resultó infactible en estas redes (orden semanas; documentado). Los dos términos estructurales básicos ya están incorporados; queda pendiente la sensibilidad a los decaimientos *gw* (0.25/0.75) y los de orden superior (tríos repetidos requerirían un término de usuario).
5. No existe un "ERGM bipartito total" válido con intercepto único: al juntar las 947 iniciativas en una sola red, la composición entre comisiones invierte los signos de la homofilia (paradoja de Simpson, verificada numéricamente); el modelo general correcto es la suite por comisión (o su versión conjunta con interceptos por red), que es lo que se reporta.
6. Con $\rho \approx 0.9$, la descomposición de impactos del modelo espacial se calcula exacta (Tabla 14) pero sus totales son efectos de equilibrio amplificados $\sim 9\times$ y su inferencia Monte Carlo no es utilizable (sorteos con $\rho \to 1$); se leen como diagnóstico del acoplamiento, no como tamaños de efecto.

En curso: robustez del modelo de eventos (excluir el bloque del plazo; imputar fechas faltantes); la variante dirigida (quién recluta a quién, con el autor principal de cada iniciativa); la extensión del modelo de eventos y de supervivencia a las indicaciones (incorporar a quienes modificaron cada artículo, no solo a quienes lo iniciaron); y el vínculo votación-artículo para clasificar artículos por su coalición de votantes.

## 7.1 Análisis pendientes, explicados

Cómo encaja cada uno en el proyecto, de más a menos importante para el paper.

### A. $\rho$ "des-mecanizado": ¿cuánto del 0.89 es contabilidad?

**El problema.** El éxito de cada convencional es la retención promedio de *sus* artículos. Si tú y yo co-firmamos el mismo artículo, su destino entra en tu éxito y en el mío. Es como dos estudiantes con nota de un trabajo grupal: sus notas se parecen, y eso no dice nada de que uno influya en el otro. Parte de $\rho = 0.89$ puede ser exactamente eso: el mismo artículo contado dos veces.

**El análisis.** Recalcular el éxito de cada par *excluyendo los artículos compartidos* y ver cuánto queda de $\rho$.

**Qué cambia en el proyecto.** Es la base de RQ3b:

- Si $\rho$ sobrevive, "el éxito es un bien de coalición" es un hallazgo real.
- Si colapsa, RQ3b se reformula como descripción.

Recomiendo hacerlo **antes** del instrumento: no tiene sentido instrumentar una correlación que podría ser aritmética.

### B. El instrumento alumni: ¿spillover o selección?

**El problema.** Aunque $\rho$ sea real, hay dos historias:

- **Spillover:** trabajar con gente efectiva te vuelve efectivo.
- **Selección:** los efectivos se buscan entre ellos.

Ambas producen el mismo patrón.

**El análisis.** Usar lazos que *existían antes* de la Convención: misma universidad y cohorte, o haber servido juntos en el Congreso. Esos lazos influyen en con quién firmas, pero no deberían afectar directamente tu éxito en la Convención. Si $\rho$ sigue alto cuando solo usamos la parte de la red "explicada por la universidad", es spillover. Si cae, era selección. Es lo que hicieron Battaglini et al. (2020) con el Congreso de EE.UU. La factibilidad es solo preliminar: 88% de los convencionales tiene educación universitaria (cerca del 78% de las díadas con ambos miembros universitarios), pero los perfiles registran el *nivel* académico, no la universidad ni el año de egreso — esos datos, y el co-servicio en el Congreso, hay que recolectarlos.

**Qué cambia en el proyecto.** Decide si podemos quitar el "a reserva de un test de identificación" que hoy acompaña a $\rho$ en el reporte y en el deck. Hay dos riesgos:

- Que el instrumento sea débil, si la universidad predice poco quién firma con quién.
- Que compañeros de universidad compartan ideología, lo que exige controlar por $\theta$.

Estimado: 2--4 días, una vez recolectados los datos.

### C. Centralidad de Katz--Bonacich: el puente teórico

**La idea.** En el modelo de Battaglini cada legislador decide cuánto esfuerzo poner, y el esfuerzo de sus socios lo vuelve más productivo. En equilibrio, el esfuerzo de cada uno es su centralidad de Katz--Bonacich: cuenta a tus socios, a los socios de tus socios, y así, con peso decreciente.

**El análisis.** Calcularla con lo que ya estimó el SDM. El resultado es un ranking de convencionales por "efectividad de equilibrio", correlacionado con el éxito observado.

**Qué cambia en el proyecto.** $\rho$ deja de ser un número estadístico suelto y queda conectado con un modelo de comportamiento. También da una figura atractiva para el paper. Toma una tarde, pero solo se puede interpretar como "equilibrio" después de A y B.

### D. Propagar el error de medición a la familia de memoria decaída

**El problema.** Las posiciones $\theta$ se estiman de los votos, con error grande (mediana 0.14, 3.6 veces el movimiento típico entre períodos). Para los modelos antiguos ya mostramos que ese ruido casi no movía nada. Pero el resultado principal de RQ2a cambió ($\lambda = 0.022$ con memoria decaída), y para *ese* modelo no lo hemos hecho.

**El análisis.** Volver a correr `code/46` sobre réplicas del bootstrap paramétrico del dynIRT de la era de normas.

**Qué cambia en el proyecto.** Cierra la objeción más obvia de un revisor a RQ2a. Es barato y lo más probable es que sobreviva (la versión anterior dio $z = 2.53$).

### E. Sensibilidad de los decaimientos gw

**El problema.** El resultado estructural favorito de RQ1, "los pares repetidos se evitan en las 7 comisiones" (la firma de la tabula rasa), depende de un parámetro que fijamos en 0.5: cuánto cuenta el segundo, tercer, cuarto socio compartido.

**El análisis.** Re-estimar el ERGM bipartito híbrido (Tabla 8) con 0.25 y 0.75.

**Qué cambia en el proyecto.** Protege el titular de RQ1 y de las conclusiones. Son horas de cómputo y poco trabajo humano.

### F. El ERGM bipartito híbrido como contribución metodológica, y la relectura por comisión

**La idea.** El ERGM híbrido de la sección 3.5 muestra dos cosas: que el enfoque estándar (proyectar las firmas a pares y juntar todas las comisiones) produce pseudo-replicación y la paradoja de Simpson, y que un ERGM bipartito con contadores por bloque separa la homofilia dentro de cada bloque del puenteo entre bloques. Eso puede ser una contribución propia del paper, no solo una herramienta.

La relectura pendiente es leer la Tabla 8 **por columna** (comisión) además de por fila (bloque). Por ejemplo, "abogados que buscan abogados" no significa lo mismo en Justicia (15 de 17 son abogados) que en Principios.

**Qué cambia en el proyecto.** Da forma al relato de RQ1 y evita sobreinterpretar signos que son pura composición.

### G. Más lejos

- **SAOM o modelos de eventos.** Son la herramienta "correcta" para red y posiciones que cambian a la vez, y un revisor la va a mencionar. Las ondas irregulares y el error de medición la complican. Es para un paper futuro.
- **Covariables parqueadas desde PoliCICS.** Covariables políticas desde prensa o BCN (liderazgos, visibilidad) y covariables de contenido de los artículos (tema). Reducirían la preocupación por variables omitidas, pero exigen recolectar datos.
- **Backlog antiguo** de menor prioridad: el RHEM por bloque, el M4 dinámico con enmendadores, el placebo-W y la W top-K del SDM.

### Orden sugerido

**D $\to$ A $\to$ B $\to$ C**, con E en paralelo (es cómputo), y F cuando empiece la escritura del paper. Así D blinda lo que ya afirmamos, y A dice si vale la pena hacer B. C solo se puede interpretar como equilibrio después de A y B.

## 7.2 Resultados de la primera tanda de análisis pendientes (corrida del 2026-10-11)

De la sección 7.1 se corrió todo lo que es solo cómputo y no requiere recolectar datos: D, A, C, E y la robustez del SDM con la red recortada a los $K$ lazos más fuertes (scripts `code/48` a `code/51`, más `code/43` con el decaimiento gw como argumento). La corrida completa tomó unos 20 minutos. Dos resultados salen blindados (D y E); uno sale *no concluyente* por una razón técnica que vale la pena entender (A); y dos matizan lo que podemos decir de RQ3b (C y top-$K$).

### D. El componente de influencia sobrevive al error de medición

**La pregunta.** Las posiciones $\theta$ se estiman de los votos, y ese termómetro es ruidoso. ¿Podría el ruido fabricar el $\lambda \approx 0.022$ de la sección 4.1?

**Cómo se respondió.** Se simularon 50 versiones alternativas de todas las votaciones de la era de normas, a partir del propio modelo estimado, y en cada versión se re-estimaron las posiciones y se re-corrió la familia completa de la sección 4.1. La dispersión de $\lambda$ entre esas 50 réplicas mide cuánto se mueve el resultado *solo por el ruido del termómetro*; la regla de Rubin la suma al error muestral para obtener un error total honesto (`code/48-m2-decay-measurement.R`; cronómetro: 0.2 minutos, 1.4 s por réplica en 8 núcleos).

**Tabla 9c — La familia de memoria decaída con el error de medición propagado (M2, el test del árbitro; $B = 50$ réplicas).**

| Memoria | $\hat\lambda$ | EE muestral | DE por medición | EE total | $z$ total | $p$ | $\hat\lambda_f$ (innovación), $p$ |
|:---|:-:|:-:|:-:|:-:|:-:|:-:|:-:|
| $m = 1$ ($\approx$ 2 semanas) | $+0.022$ | 0.0066 | 0.0029 | 0.0072 | 3.08 | .002 | $-0.008$, $p = .26$ |
| $m = 2$ ($\approx$ 1 mes) | $+0.022$ | 0.0068 | 0.0030 | 0.0074 | 2.97 | .003 | $-0.007$, $p = .42$ |
| $m = 3$ ($\approx$ 6 semanas) | $+0.021$ | 0.0067 | 0.0030 | 0.0074 | 2.89 | .004 | $-0.005$, $p = .62$ |

**Lectura.** El ruido del termómetro mueve $\lambda$ menos de la mitad de lo que lo mueve el azar muestral (0.003 contra 0.007), y aun sumando ambos el componente de influencia queda a unos tres errores estándar de cero en las tres memorias; la innovación futura sigue sin predecir nada. Un detalle que refuerza la lectura: en las réplicas, $\lambda$ sale en promedio algo *mayor* que el original (0.028 a 0.031), así que el ruido de medición no fabrica el efecto — si algo, lo atenúa. Con efectos fijos de fecha y sin innovación (M1), el resultado es el mismo ($z$ total entre 2.95 y 3.25). La versión para la abuela: repetimos el experimento cincuenta veces con un termómetro que se equivoca a propósito, y el resultado no se movió.

### E. La firma de la tabula rasa no depende del decaimiento gw

**La pregunta.** El término de pares repetidos (`gwdsp`) tiene un parámetro de decaimiento, fijado en 0.5, que decide cuánto pesa el segundo, tercer, cuarto socio compartido. ¿El resultado de que los pares repetidos se evitan en las siete comisiones depende de esa elección?

**Cómo se respondió.** Se re-estimó el ERGM bipartito híbrido completo de la Tabla 8, con su bootstrap de 500 réplicas, con decaimientos 0.25 y 0.75 (`code/43-bipartite-hybrid-boot.R 0.25` y `0.75`; 9.1 minutos cada uno).

**Tabla 8b — Pares repetidos (`gwdsp`) con tres decaimientos (todas con $p < 10^{-4}$ por bootstrap de iniciativas).**

| | C1 | C2 | C3 | C4 | C5 | C6 | C7 |
|:---|:-:|:-:|:-:|:-:|:-:|:-:|:-:|
| decaimiento 0.25 | $-0.46$ | $-0.31$ | $-0.43$ | $-0.17$ | $-0.25$ | $-0.39$ | $-0.27$ |
| decaimiento 0.5 (Tabla 8) | $-0.47$ | $-0.31$ | $-0.43$ | $-0.16$ | $-0.23$ | $-0.38$ | $-0.25$ |
| decaimiento 0.75 | $-0.46$ | $-0.30$ | $-0.43$ | $-0.14$ | $-0.20$ | $-0.37$ | $-0.22$ |

**Lectura.** La firma estructural es prácticamente idéntica con los tres decaimientos. Y el resto de la Tabla 8 tampoco se mueve: en los 350 coeficientes restantes, el cambio mediano es de 0.013; de los 102 significativos ($p < .05$), ninguno cambia de signo, y los que cruzan el umbral de .05 en una u otra dirección (9 salen, 13 entran) son todos casos que ya estaban en el borde ($p$ entre .03 y .12 según el decaimiento). La única pieza que sí depende del decaimiento es la de *firmadores seriales* (`gwb1degree`), lo cual es esperable porque el decaimiento define ese término: en C6 pasa de $+3.92$ (0.25) a $+1.22$ (0.5) y a $-0.15$ (0.75), y en C1, C2, C4 y C7 se vuelve negativo y significativo con 0.75. Conclusión práctica: `gwdsp` y la lectura de perfil de la Tabla 8 son robustos; el signo de `gwb1degree` no debe interpretarse sustantivamente — funciona como control.

### A. $\rho$ "des-mecanizado": el diseño aprobado no es legible, y por qué

**El puente.** Primero, lo que sí quedó claro: excluir del éxito los artículos de las mega-iniciativas (decisión del autor, para que $y$ y $W$ usen el mismo universo) casi no mueve el SDM: $\rho = 0.891$ con ellas (el número oficial) y $0.878$ sin ellas (ML, `code/49-sdm-demechanized.R`).

**Lo que no funcionó.** El diseño comparaba el rezago ingenuo $Wy$ con el rezago limpio (cada vecino aporta su retención solo en artículos que $i$ no firmó) usando el mismo estimador para ambos: 2SLS con instrumentos $W^2X$. Los resultados no tienen interpretación:

**Tabla 13b — $\rho$ ingenuo vs limpio (2SLS) y el puente ML.**

| Especificación | $y$ | Rezago | Estimador | $\hat\rho$ (EE) | $p$ | $n$ | $F$ 1ª etapa |
|:---|:---|:-:|:-:|:-:|:-:|:-:|:-:|
| puente | con mega-iniciativas (oficial) | ingenuo | ML | 0.891 (0.062) | $<.001$ | 154 | — |
| puente | sin mega-iniciativas | ingenuo | ML | 0.878 (0.068) | $<.001$ | 154 | — |
| principal | sin mega-iniciativas | ingenuo | 2SLS | 4.85 (0.52) | $<.001$ | 154 | 31.0 |
| principal | sin mega-iniciativas | limpio | 2SLS | $-0.45$ (0.47) | .34 | 154 | 3.9 |
| rob. (a) desc. por comisión | sin mega-iniciativas | ingenuo | 2SLS | 3.05 (0.50) | $<.001$ | 154 | 58.6 |
| rob. (a) desc. por comisión | sin mega-iniciativas | limpio | 2SLS | 0.48 (0.36) | .19 | 154 | 3.1 |
| rob. (b) con mega-iniciativas | con mega-iniciativas | ingenuo | 2SLS | 4.42 (0.45) | $<.001$ | 154 | 33.1 |
| rob. (b) con mega-iniciativas | con mega-iniciativas | limpio | 2SLS | 0.25 (0.48) | .61 | 154 | 4.8 |
| diag. sin cuartil mecánico sup. | sin mega-iniciativas | ingenuo | 2SLS | 5.53 (0.69) | $<.001$ | 115 | 14.9 |
| diag. sin cuartil mecánico sup. | sin mega-iniciativas | limpio | 2SLS | $-2.34$ (0.69) | $<.001$ | 115 | 1.6 |

Un $\rho$ de 4.85 es imposible en un modelo espacial: por definición tiene que estar entre $-1$ y $1$ (el ML, con los mismos datos, da 0.878). El diagnóstico (`results/tables/M3_sdm_demechanized_diag.csv`) muestra por qué. La red de co-firma es tan densa — cada convencional tiene en la mediana 96 co-firmantes — que el "promedio de los promedios de mis vecinos" ($W^2X$) es casi idéntico al "promedio de mis vecinos" ($WX$), que ya está en el modelo: lo explica en un 99.6% (mediana; mínimo 97%). Los instrumentos repiten información que el modelo ya tiene, y sin la restricción que el ML impone a $\rho$ (el jacobiano), nada impide que la estimación se salga del rango posible; de hecho, una regresión simple con el rezago tampoco lo respeta (4.5 con el ingenuo, $-1.2$ con el limpio). Los $F$ de primera etapa de los rezagos limpios (1.6 a 4.8) confirman instrumentos débiles.

**Qué queda en pie.** Nada de la Tabla 13b permite decir cuánto de $\rho$ es contabilidad: la pregunta sigue abierta. La única evidencia disponible es la descriptiva de la exploración previa — la correlación entre el éxito propio y el de los vecinos cae de 0.82 a 0.59 al limpiar los artículos compartidos, y en la mediana el 27% del promedio de los vecinos viene de artículos que uno también firmó (29% si se cuentan las mega-iniciativas) —, y la advertencia "a reserva de un test de identificación" sobre $\rho$ debe mantenerse en todo el texto. La versión para la abuela: queríamos comparar dos balanzas con la misma pesa, pero la pesa que elegimos no sirve en esta red; hay que cambiar de pesa, no de pregunta.

### C. Katz--Bonacich: la efectividad de equilibrio

**Qué se calculó.** Para cada convencional, su efectividad "propia" $a_i$ (lo que el SDM predice con sus atributos y los de sus co-firmantes, sin multiplicador de red) y su efectividad de equilibrio $b = (I - \hat\rho W)^{-1} a$, la centralidad de Katz--Bonacich ponderada del modelo de Battaglini et al. (`code/50-sdm-katz-bonacich.R`; con $W$ normalizada por filas, la versión sin ponderar es la misma constante para todos, así que solo la ponderada informa).

**Resultados (y oficial; con $y$ sin mega-iniciativas casi idéntico).** El ranking de equilibrio y el propio son muy parecidos: $r(a, b) = 0.90$. El multiplicador de red ($b - a$) tiene una varianza equivalente al 39% de la de $b$: reordena, pero no reescribe. La correlación de $b$ con el éxito observado es 0.80 (Spearman 0.80), pero eso es casi por construcción — $b$ es el valor ajustado del SDM —, no una validación externa. Los diez primeros por efectividad de equilibrio: Politzer, Pustilnick, Namor, Céspedes, Atria, Delgado, Stingo, Fuchslocher, Domínguez y Abarca (Damaris).

**Lectura.** El cálculo funciona y deja la figura lista para el paper, pero su lectura como *equilibrio de un juego de esfuerzo* hereda todo lo que no sabemos de $\rho$: hasta resolver A (y, después, el instrumento), $b$ es un ranking descriptivo del modelo, no una medida de efectividad estratégica.

### $W$ top-$K$: ¿dónde vive la correlación espacial?

**La pregunta.** El SDM usa a todos los co-firmantes de cada convencional (mediana: 96). ¿El resultado depende de esa cola larga de lazos débiles? Se re-estimó el SDM conservando para cada convencional solo sus $K$ lazos más fuertes (`code/51-sdm-topk.R`).

**Tabla 13c — El SDM con la red recortada a los $K$ lazos más fuertes (ML; $n = 154$).**

| $K$ | $\hat\rho$ ($y$ oficial) | $\hat\rho$ ($y$ sin mega-inic.) | co-firmantes: distancia al pívot, $\hat\gamma$ ($p$), $y$ oficial | ídem, $y$ sin mega-inic. |
|:-:|:-:|:-:|:-:|:-:|
| 5 | 0.70 | 0.68 | $-0.04$ (.29) | $-0.04$ (.37) |
| 10 | 0.71 | 0.71 | $+0.01$ (.87) | $-0.01$ (.88) |
| 20 | 0.84 | 0.84 | $-0.02$ (.83) | $-0.04$ (.65) |
| 40 | 0.90 | 0.89 | $-0.19$ (.050) | $-0.25$ (.020) |
| todos | 0.89 | 0.88 | $-0.27$ (.050) | $-0.31$ (.040) |

**Lectura.** Dos cosas distintas. Primera, $\rho$ es alto aun con solo los cinco lazos más fuertes (0.70) y sube a medida que se suma vecindario: la correlación de éxitos vive en el núcleo de cada vecindario y la cola la refuerza. (Ojo: los lazos más fuertes son también los que más artículos comparten — correlación 0.72 entre peso del lazo y solapamiento —, así que este ejercicio *no* separa la parte mecánica; esa sigue siendo la pregunta de A.) Segunda, y más importante para el relato: el efecto de la *distancia al pívot de los co-firmantes* — el resultado que la presentación destaca como "los atributos de tus co-firmantes sí predicen" — solo aparece cuando el vecindario incluye 40 o más co-firmantes, y siempre en el borde ($p$ entre .02 y .05). Es una propiedad del vecindario amplio, no de los socios cercanos, y es frágil: en el paper debe presentarse con esa cautela.

### Síntesis de la tanda

RQ2a y RQ1 salen blindadas: el componente de influencia de la era de normas resiste el error de medición ($z \approx 3$ en las tres memorias) y la firma de la tabula rasa resiste el decaimiento gw (siete de siete comisiones, tres decaimientos). RQ3b queda donde estaba, con dos precisiones: $\rho \approx 0.88$ es estable a la definición del éxito y a recortar la red hasta 20 vecinos, pero cuánto de él es contabilidad sigue sin respuesta (el estimador elegido no sirvió en una red tan densa), y el efecto de la distancia al pívot de los co-firmantes es frágil.

# Anexo A. RQ2a con el termómetro estándar: la ruta original

*Este anexo conserva, tal como se construyó, el análisis original de RQ2a: el panel completo con el $\theta$ estándar (todas las votaciones), sus ventanas y dosis, las defensas del nulo, y la primera versión del hallazgo de la era de normas con su blindaje. La sección 4.1 del cuerpo principal lo supersede: allí la familia de modelos usa solo la era de normas, el termómetro de régimen homogéneo y el reloj estricto de las exposiciones.*

Si la red influyera sobre las ideas, la posición de tus co-firmantes debería arrastrar la tuya con el tiempo. Definimos la exposición de $i$ en la onda $t$ de su comisión como la posición media de sus co-firmantes, ponderada por la intensidad de la colaboración acumulada:

$$E_{i,t} = \frac{\sum_{j \neq i} w_{ij,t}\, \theta_{j,t}}{\sum_{j \neq i} w_{ij,t}},$$

donde $w_{ij,t}$ es el número de veces que $i$ y $j$ co-firmaron desde el inicio hasta la onda $t$ (las ondas son los informes de indicaciones de cada comisión; ver Figura 1), y $\theta_{j,t}$ es el voto revelado de $j$ en ese momento. El modelo de regresión estimado es un panel con efectos fijos individuales:

$$\Delta\theta_{i,t} = \alpha_i + \beta\,\theta_{i,t-1} + \lambda\,E_{i,t-1} + \varepsilon_{it},$$

donde $\Delta\theta_{i,t} = \theta_{i,t} - \theta_{i,t-1}$ es el cambio de posición, $\alpha_i$ absorbe todo lo estable de cada convencional (el estimador "within" usa solo la variación de cada persona respecto de su propia media), $\beta$ captura la reversión a la media y $\lambda$ es el parámetro de interés: si $\lambda > 0$, me muevo hacia donde está mi vecindario. Errores agrupados por convencional; 4.355 observaciones persona-onda.

La tabla completa, incluyendo las dos preguntas de robustez que importan — ¿cambia el resultado según la ventana temporal? (¿pudo la influencia operar temprano, sobre los novatos, y agotarse?) y ¿cambia según cuánta historia carga la exposición? (¿cuál es la "dosis" relevante?):

**Tabla A1 — M2: influencia de la exposición sobre el cambio de posición, por ventana temporal y dosis de exposición (FE por convencional).**

| Ventana temporal | Definición de exposición | $\hat\lambda$ | EE | $p$ | N |
|:---|:---|:-:|:-:|:-:|:-:|
| Completa | Acumulada desde T0 | $+0.007$ | 0.004 | $0.119$ | 4.355 |
| Completa | Solo última onda | $+0.007$ | 0.013 | $0.60$ | 463 |
| Completa | Últimas 2 ondas | $+0.003$ | 0.009 | $0.72$ | 1.504 |
| Completa | Últimas 3 ondas | $-0.002$ | 0.007 | $0.76$ | 2.447 |
| Completa | Decaimiento $\lambda_w = 0.25$ | $+0.008$ | 0.004 | $0.051$ | 4.355 |
| Completa | Decaimiento $\lambda_w = 0.50$ | $+0.008$ | 0.004 | $0.042$ | 4.355 |
| Completa | Decaimiento $\lambda_w = 0.75$ | $+0.007$ | 0.004 | $0.078$ | 4.355 |
| Completa | Falsificación: exposición futura | $+0.010$ | 0.004 | $0.030$ | 3.329 |
| Temprana (ondas $\leq$ 31-mar) | Acumulada | $+0.005$ | 0.007 | $0.50$ | 1.586 |
| Temprana | Últimas 2 ondas | $+0.013$ | 0.014 | $0.35$ | 955 |
| Temprana | Últimas 3 ondas | $+0.002$ | 0.010 | $0.81$ | 1.466 |
| Temprana | Decaimiento $\lambda_w = 0.25$ | $+0.005$ | 0.007 | $0.46$ | 1.586 |
| Temprana | Decaimiento $\lambda_w = 0.50$ | $+0.005$ | 0.007 | $0.48$ | 1.586 |
| Temprana | Decaimiento $\lambda_w = 0.75$ | $+0.005$ | 0.007 | $0.49$ | 1.586 |
| Temprana | Falsificación: exposición futura | $+0.006$ | 0.007 | $0.41$ | 1.587 |
| Tardía (ondas $\geq$ 1-abr) | Acumulada | $+0.011$ | 0.005 | $0.018$ | 2.769 |
| Tardía | Solo última onda | $-0.002$ | 0.018 | $0.92$ | 332 |
| Tardía | Últimas 2 ondas | $-0.006$ | 0.008 | $0.45$ | 549 |
| Tardía | Últimas 3 ondas | $-0.011$ | 0.008 | $0.21$ | 981 |
| Tardía | Decaimiento $\lambda_w = 0.25$ | $+0.009$ | 0.004 | $0.032$ | 2.769 |
| Tardía | Decaimiento $\lambda_w = 0.50$ | $+0.011$ | 0.004 | $0.008$ | 2.769 |
| Tardía | Decaimiento $\lambda_w = 0.75$ | $+0.011$ | 0.004 | $0.011$ | 2.769 |
| Tardía | Falsificación: exposición futura | $+0.010$ | 0.004 | $0.004$ | 1.742 |

Sobre las ventanas: la ventana ideal para la hipótesis "la influencia operó temprano sobre los nuevos" sería el primer mes de la Convención, pero ahí la red de co-firma no existía todavía (las primeras iniciativas son de noviembre; los primeros informes, de enero-febrero — Figura 1). Las ventanas factibles cortan la era de colaboración activa en sus dos primeros meses (febrero-marzo de 2022) y el resto (abril-junio). El patrón: en la ventana temprana no hay nada; en la tardía varios coeficientes se vuelven significativos ($+0.009$ a $+0.011$) — pero su falsificación también ($+0.010$, $p = 0.004$), y con la misma magnitud. La historia de los novatos susceptibles exigiría exactamente lo contrario (efecto temprano, falsificación limpia).

Y los tres modelos de decaimiento — los únicos de la Tabla A1 que rozan la significancia — reportados completos:

**Tabla A4 — Los tres modelos de decaimiento, completos (ventana completa; FE por convencional, EE cluster por convencional).**

| | $\lambda_w = 0.25$ | $\lambda_w = 0.50$ | $\lambda_w = 0.75$ |
|:---|:-:|:-:|:-:|
| Exposición rezagada $\hat\lambda$ | $+0.008^{+}$ | $+0.008^{*}$ | $+0.007^{+}$ |
| (EE) | (0.004) | (0.004) | (0.004) |
| Posición rezagada $\theta_{i,t-1}$ ($\hat\beta$, reversión a la media) | $-0.663^{***}$ | $-0.663^{***}$ | $-0.663^{***}$ |
| (EE) | (0.024) | (0.024) | (0.024) |
| N (persona-onda) | 4.355 | 4.355 | 4.355 |
| $R^2$ within | 0.353 | 0.353 | 0.353 |

La lectura es idéntica en las tres columnas: el ajuste del modelo lo carga casi entero la reversión a la media ($\hat\beta \approx -0.66$, invariante a la definición de exposición), y la exposición aporta un margen chico que roza la significancia — el mismo margen que la falsificación de la Tabla A1 deja sin interpretación causal.

La falsificación merece su propia explicación. Si el coeficiente de la exposición *pasada* reflejara influencia causal, la exposición *futura* no debería "predecir" el cambio de hoy. Pero lo hace — en la ventana completa incluso algo más que la pasada ($+0.010$ contra $+0.007$), y en la tardía exactamente igual. Esa simetría es la firma de la selección: la exposición no causa el cambio — acompaña al cambio, antes y después, porque elijo co-firmantes hacia cuya posición ya me estoy moviendo. Una precaución que verificamos en serio: como la exposición es acumulada, la pasada y la futura son casi la misma variable (correlación 0.995 en niveles; 0.93 dentro de cada persona), así que compararlas por separado no basta. El test limpio separa la *novedad*: descomponemos la exposición futura en la parte que ya estaba en la pasada y la parte nueva (las co-firmas que voy a agregar y los movimientos de mis socios futuros), y ponemos ambas en la misma regresión. El resultado es nítido: la parte nueva del futuro predice mi cambio de hoy ($+0.062$, $p = 0.007$) y la exposición pasada, condicional en ella, queda en cero ($p = 0.71$). Me muevo hoy hacia donde estará mi vecindario de mañana — no hacia donde estuvo el de ayer. Es la definición operativa de selección. Un chequeo adicional en la misma línea: como casi todas las ondas caen después del cambio de reglas del 15-feb-2022, re-estimamos el panel usando un $\theta$ recalculado solo con las votaciones de la era de dos tercios (mismo régimen de agenda para toda la serie). Los coeficientes suben — $+0.021$ la exposición pasada, $+0.020$ la futura, ambos $p < 10^{-3}$ — y la simetría en *niveles* se mantiene. Pero ese chequeo tiene una segunda parte — correr el test limpio de innovación con ese termómetro de régimen homogéneo — y lo que aparece ahí merece espacio propio: lo contamos al cierre de la sección.

¿Y si el nulo fuera falta de poder? La versión para la abuela: imagina que quieres saber si tu grupo de amigas te cambia los gustos musicales. Hay dos formas de que el experimento fracase sin que signifique nada: que tus amigas ya tengan exactamente tus gustos (no habría nada que copiar — sin espacio), o que tu termómetro de gustos sea tan malo que no note cambios chicos (sin instrumento). Verificamos ambas. Espacio: la distancia promedio entre la posición de cada convencional y la de su vecindario es 0.59; si los vecindarios se armaran al azar sería 2.25 — la selección cerró el 74% del espacio, pero el 0.59 restante es espacio real donde la influencia se habría notado. Instrumento: el efecto mínimo detectable con nuestros datos es $\lambda = 0.012$ (es decir, habríamos detectado una influencia que cerrara apenas 1.2% de la distancia por onda); lo estimado es $0.007$, por debajo incluso de eso. Conclusión: hubo espacio y hubo instrumento — la influencia simplemente no está, o es sustantivamente despreciable. Y la última objeción posible: $\theta$ no se observa — se estima desde los votos, con error. ¿No estará el nulo fabricado por ese ruido? Lo medimos y lo propagamos. Primero el tamaño del ruido: re-simulamos 50 veces las votaciones desde el propio modelo dinIRT y re-estimamos $\theta$ en cada réplica (bootstrap paramétrico); el error de medición resultante tiene mediana 0.14 — grande: 3.6 veces el movimiento mediano de $\theta$ entre períodos consecutivos (0.04). Después la propagación: para cada una de las 50 versiones de $\theta$ reconstruimos exposición, cambios y el modelo FE completo, y miramos cuánto se mueve $\hat\lambda$ entre réplicas. Respuesta: poco — desviación 0.0014 entre réplicas contra un error muestral de 0.0036, porque el ruido de cada persona-período se promedia sobre 154 convencionales y todas las ondas. El error total honesto (regla de Rubin: muestral más medición) es 0.0039, casi igual al muestral solo, y el efecto mínimo detectable queda en $\lambda = 0.011$: aun cobrándole al modelo todo el error de medición, habríamos detectado una influencia que cerrara 1.1% de la distancia por onda, y lo estimado ($+0.007$) sigue por debajo. El nulo no es un artefacto del termómetro.

La Figura 11 resume la sección completa en dos paneles. En (a), entre personas, posición y exposición van pegadas ($r = 0.95$): elegimos vecindarios que se nos parecen. En (b), dentro de cada persona, la nube de cambios es casi vertical (el $r = 0.36$ crudo que queda es el co-movimiento común de cada fecha — todos los $\theta$ se mueven algo en los mismos días — y es exactamente lo que el modelo FE absorbe). Y el detalle más exigente: los puntos ámbar de (a) son el 5% más alejado de la recta — la gente cuyo vecindario *no* se le parece, es decir, los únicos con espacio grande para ser arrastrados. Si hubiera influencia, ahí debería vérsele. En (b) esos mismos puntos caen como nube sin pendiente ($r = -0.04$): ni siquiera los más desalineados se mueven hacia su vecindario.

![Figura 11. Selección vs. influencia: (a) entre personas, posición propia y del vecindario correlacionan 0.95; en ámbar, el 5% más alejado de la recta. (b) Los cambios onda a onda dentro de cada persona: los mismos puntos ámbar caen sin pendiente ($r = -0.04$).](../results/figures/m2_selection_vs_influence_preview.pdf){width=100%}

**La excepción con sello: la era de normas, medida con su propio termómetro.** El chequeo de régimen que cerró la discusión de la falsificación tiene una segunda parte, y es la más interesante del arco de influencia. El razonamiento: si la ventana que importa es la de las *normas* (del 15-feb al 14-may-2022, cuando el Pleno votó contenido constitucional bajo la regla de 2/3), el termómetro conceptualmente correcto para esa ventana es el $\theta$ estimado *solo* con las votaciones de esa era — un único régimen de agenda para toda la serie, sin mezclar la política reglamentaria de 2021 con la constitucional de 2022. Dos precisiones de diseño. Primera: la "ventana de normas" resulta ser casi todo el panel — todas las ondas de indicaciones caen entre febrero y mayo — así que no estamos sub-muestreando: la muestra es la misma y lo que cambia es el instrumento de medición (las filas de $\theta$ estándar de la tabla reproducen, por eso, los resultados de la ventana completa). Segunda: el test es el mismo *horse race* de arriba — exposición pasada e innovación del futuro en la misma regresión — que con el $\theta$ estándar mata al lag ($p = 0.71$).

**Tabla A2 — La ventana de normas con dos termómetros: $\theta$ estándar vs. $\theta$ de régimen homogéneo (era 2/3). FE por convencional; errores agrupados por convencional.**

| Termómetro | Término | Coef. | EE | $p$ | N |
|:---|:---|:-:|:-:|:-:|:-:|
| $\theta$ estándar | Exposición pasada (sola) | $+0.007$ | 0.004 | 0.12 | 4.355 |
| $\theta$ estándar | Exposición futura (falsificación) | $+0.010$ | 0.004 | 0.030 | 3.329 |
| $\theta$ estándar | Horse race: pasada | $+0.002$ | 0.005 | 0.71 | 3.328 |
| $\theta$ estándar | Horse race: innovación del futuro | $+0.062$ | 0.023 | 0.007 | 3.328 |
| $\theta$ era-2/3 | Exposición pasada (sola) | $+0.021$ | 0.005 | $<10^{-4}$ | 4.065 |
| $\theta$ era-2/3 | Exposición futura (falsificación) | $+0.020$ | 0.006 | $2\times 10^{-4}$ | 3.038 |
| $\theta$ era-2/3 | **Horse race: pasada** | $\mathbf{+0.016}$ | 0.006 | $\mathbf{0.007}$ | 3.038 |
| $\theta$ era-2/3 | Horse race: innovación del futuro | $+0.053$ | 0.022 | 0.014 | 3.038 |

Con el termómetro del propio régimen el resultado cambia de naturaleza: la exposición pasada sobrevive al test limpio ($+0.016$, $p = 0.007$) *junto a* la innovación ($+0.053$) — las dos cosas a la vez: el componente de selección sigue ahí (y grande), y aparece un componente de acomodo hacia el vecindario que el $\theta$ estándar no dejaba ver, probablemente porque mezclar dos regímenes de agenda en la estimación de $\theta$ diluye justo el movimiento fino dentro de la era.

El horse race, reportado completo (los dos termómetros, todas las covariables del modelo):

**Tabla A5 — El horse race completo: $\Delta\theta_{i,t} = \alpha_i + \beta\,\theta_{i,t-1} + \lambda_{lag}\,E_{i,t-1} + \lambda_f\,\tilde E_{i,t+1} + \varepsilon_{it}$ (FE por convencional, EE cluster).**

| | $\theta$ estándar | $\theta$ era-2/3 |
|:---|:-:|:-:|
| Posición rezagada $\theta_{i,t-1}$ ($\hat\beta$) | $-0.651^{***}$ (0.026) | $-0.723^{***}$ (0.029) |
| Exposición pasada $\hat\lambda_{lag}$ | $+0.002$ (0.005), $p=.71$ | $\mathbf{+0.016^{**}}$ (0.006), $p=.007$ |
| Innovación del futuro $\hat\lambda_f$ | $+0.061^{**}$ (0.023), $p=.007$ | $+0.053^{*}$ (0.022), $p=.014$ |
| N (persona-onda) | 3.328 | 3.038 |
| $R^2$ within | 0.366 | 0.404 |

Antes de creerle, lo sometimos a los dos ataques obvios (Tabla A3). Primero: ¿no será un artefacto del termómetro nuevo? El $\theta$ era-2/3 se estima con menos votaciones que el estándar, así que carga más error de medición. Lo propagamos entero — 50 réplicas que re-simulan las votaciones de la era desde el propio modelo, re-estiman el dynIRT, reconstruyen el panel y re-corren el *horse race* —: la dispersión del lag entre réplicas (0.0028) es la mitad del error muestral (0.0056), la media entre réplicas ($+0.027$) queda incluso por encima del estimado base — si algo, el error de medición *atenúa* —, y con el error total de Rubin el lag queda en $z = 2.53$ ($p \approx 0.011$). Segundo: ¿cuándo ocurre? Partimos la era en dos. En el arranque (feb--mar) el acomodo es fuerte ($+0.021$, EE 0.008) y la innovación no se distingue de cero; hacia el final (abr--may) el acomodo se desvanece a marginal ($+0.007$, EE 0.004, $p \approx 0.08$) y vuelve a mandar la selección (innovación $+0.041$, $p = 0.03$).

**Tabla A3 — Blindaje del hallazgo era-2/3: propagación del error de medición y sub-ventanas.**

| Chequeo | Cantidad | Valor |
|:---|:---|:-:|
| Medición (B = 50 réplicas del dynIRT de la era) | Lag medio entre réplicas | $+0.027$ |
| | DE entre réplicas (solo medición) | 0.0028 |
| | EE total (Rubin: muestral + medición) | 0.0063 |
| | $z$ del lag con EE total | $\mathbf{2.53}$ |
| Sub-ventana feb15--mar31 ($N = 1.296$) | Lag (EE) | $+0.021$ (0.008) |
| | Innovación (EE) | $+0.033$ (0.029), n.s. |
| Sub-ventana abr1--may14 ($N = 1.742$) | Lag (EE) | $+0.007$ (0.004) |
| | Innovación (EE) | $+0.041$ (0.019) |

La lectura que defendemos, con su etiqueta honesta: dentro de la era de normas, y medido con posiciones de régimen homogéneo, aparece un componente de influencia acotado — del orden de cerrar 1.6% de la distancia al vecindario por onda — que sobrevive la falsificación de innovación y la propagación del error de medición, y que se concentra en el *arranque* del régimen de 2/3: cuando la aritmética de los 103 votos se estrenó y las posiciones tuvieron que asentarse bajo la regla nueva, los convencionales se acomodaron algo hacia sus vecindarios de trabajo; con el régimen ya rodado, el margen se agotó y quedó de nuevo solo la selección. El titular de la sección no se voltea — se refina: selección como regla del proceso completo; acomodo temprano bajo la regla nueva como excepción acotada y fechada. (La cautela de siempre aplica aquí con más fuerza: lag e innovación conviven, así que esto es evidencia de *coexistencia* de canales, no una estimación causal limpia — la homofilia latente no desaparece por cambiar el termómetro.)

# Anexo B. RQ2a con exposición acumulada: la segunda familia

*Este anexo conserva la familia intermedia de RQ2a: la era de normas con el termómetro de régimen homogéneo y el reloj estricto, pero con la **exposición acumulada** (toda la historia de co-firma desde noviembre) como regresor. La sección 4.1 del cuerpo principal la supersede con la exposición de memoria acotada; los resultados son cualitativamente idénticos.*

¿La red mueve las posiciones? Esta sección responde usando *solo* el tramo del proceso donde las posiciones tenían espacio real para moverse: la **era de normas** (15-feb a 14-may-2022), cuando el Pleno votó contenido constitucional bajo la regla de 2/3. La decisión de restringirse a esa era tiene dos motivos. Primero, es donde vive la dinámica: antes de febrero se votaba reglamento y procedimiento por mayoría simple — otra agenda, otro juego. Segundo, el termómetro: las posiciones $\theta_{i,t}$ se estiman de los votos, y mezclar dos regímenes de agenda en una sola estimación diluye justo el movimiento fino que queremos medir; aquí todo usa el $\theta$ de **régimen homogéneo** — re-estimado exclusivamente con las votaciones de la era. (La ruta original — el panel completo con el $\theta$ estándar, que entrega un nulo global — queda íntegra en el Anexo A.)

El modelo. La exposición de $i$ en la onda $t$ es la posición media de sus co-firmantes, ponderada por la intensidad de colaboración acumulada:

$$E_{i,t} = \frac{\sum_{j \neq i} w_{ij,t}\,\theta_{j,t}}{\sum_{j \neq i} w_{ij,t}},$$

y la familia de modelos es un panel de efectos fijos sobre el cambio de posición:

$$\Delta\theta_{i,t} \;=\; \alpha_i \;+\; \mu_t \;+\; \beta\,\theta_{i,t-1} \;+\; \lambda\,E_{i,t-1} \;+\; \lambda_f\,\tilde E_{i,t+2} \;+\; \varepsilon_{it},$$

donde cada pieza tiene un trabajo intuitivo: $\alpha_i$ (efecto fijo por convencional) absorbe todo lo estable de cada persona — el modelo solo usa cómo cada uno se mueve respecto de su propio promedio; $\mu_t$ (efecto fijo por fecha de onda) absorbe los *shocks comunes* de la era — el pánico de las encuestas, los acuerdos transversales de abril-mayo: todo lo que movía a todos a la vez; $\beta$ captura la reversión a la media; y $\lambda$ es el parámetro de interés: si $\lambda > 0$, me muevo hacia donde estaba mi vecindario.

**El reloj de las exposiciones merece su propio párrafo, porque es fácil equivocarse.** Las posiciones se estiman de los votos, así que con los votos emitidos en $t$ se calcula la posición — y por tanto la exposición — de $t{+}1$. Dos consecuencias. Hacia adelante: si queremos una "exposición futura" genuinamente futura — no contaminada por votos contemporáneos al cambio que estamos explicando — no basta $t{+}1$ (que se construyó con votos de $t$): hay que ir a $t{+}2$. Hacia atrás: si queremos saber qué influyó en un convencional cuando decidió cómo votar en $t$, habría que usar al menos los votos de $t{-}1$ — es decir, la exposición medida en $t$; pero usar la exposición contemporánea como explicación es demasiado contraintuitivo (y quien no lo encuentre contraintuitivo dirá, con razón, "ándate uno más atrás"), así que usamos los votos de $t{-}2$: la **exposición medida en $t{-}1$**. En resumen: rezago en $t{-}1$, innovación desde $t{+}2$. (La raíz técnica es la misma en ambas puntas: el dynIRT es un suavizador de dos lados, y $t{\pm}1$ queda demasiado cerca de la ventana del cambio. Y no es precaución de papel: si se usa la exposición contemporánea $E_{i,t}$ como regresor, los coeficientes se disparan a valores mecánicamente contaminados.)

La *innovación* $\tilde E_{i,t+2}$ es la parte de la exposición futura que la pasada no contenía (el residuo within de $E_{t+2}$ sobre $E_{t-1}$). Es el test del árbitro contra la selección: si lo que llamamos "influencia" fuera en realidad que elijo co-firmantes hacia cuya posición ya me estoy moviendo, entonces *hacia dónde va* mi vecindario debería predecir mi cambio de hoy, y la exposición pasada debería morir al controlarla. Los tres modelos:

**Tabla B1 — La familia de la era de normas: básico, shocks comunes, y el test del árbitro (FE por convencional; EE cluster por convencional).**

| | M0 básico | M1 + FE fecha | M2 + innovación $t{+}2$ |
|:---|:-:|:-:|:-:|
| Posición rezagada $\theta_{i,t-1}$ ($\hat\beta$) | $-0.699^{***}$ (0.027) | $-0.702^{***}$ (0.028) | $-0.755^{***}$ (0.038) |
| Exposición pasada $\hat\lambda$ ($E_{i,t-1}$) | $+0.021^{***}$ (0.005) | $+0.020^{***}$ (0.005) | $\mathbf{+0.020^{**}}$ (0.007), $p=.003$ |
| Innovación $\hat\lambda_f$ ($\tilde E_{i,t+2}$) | — | — | $-0.002$ (0.018), $p=.91$ |
| FE de fecha ($\mu_t$) | no | sí | sí |
| N (persona-onda) | 4.065 | 4.065 | 2.011 |
| $R^2$ within | 0.366 | 0.383 | 0.369 |

Cómo leer la secuencia. **M0** establece la asociación básica: dentro de cada persona, moverse sigue a la exposición pasada ($+0.021$, $p < 10^{-4}$) — cerrar un 2% de la distancia al vecindario por onda. **M1** le quita la explicación más barata: no son los shocks comunes de la era — con efectos fijos de fecha el coeficiente casi no se mueve ($+0.020$). **M2** es el test decisivo: la innovación estrictamente futura no predice nada ($-0.002$, $p = .91$) y la exposición pasada queda en pie ($+0.020$, $p = .003$). La firma de la selección — el futuro "prediciendo" el presente — no sobrevive el reloj estricto; el componente de influencia sí. (La media-vuelta honesta: que la innovación a $t{+}2$ muera admite dos lecturas — que la selección aparente de los tests con $t{+}1$ era fuga contemporánea del suavizador, o que $t{+}2$ es un proxy demasiado lejano de hacia-dónde-va-el-vecindario. La primera favorece la influencia; la segunda solo dice que el test perdió filo. Ambas conviven con un hecho: el rezago no se cae.)

¿Y si la memoria relacional no es acumulada sino que se desvanece? La exposición con *decaimiento* pondera más la colaboración reciente ($w_{ij}$ con pesos $\lambda_w^{t-s}$ sobre los incrementos de co-firma):

**Tabla B2 — Los tres modelos de decaimiento en la era de normas (FE por convencional y por fecha; EE cluster).**

| | $\lambda_w = 0.25$ | $\lambda_w = 0.50$ | $\lambda_w = 0.75$ |
|:---|:-:|:-:|:-:|
| Posición rezagada $\theta_{i,t-1}$ ($\hat\beta$) | $-0.700^{***}$ (0.028) | $-0.701^{***}$ (0.028) | $-0.701^{***}$ (0.028) |
| Exposición con decaimiento $\hat\lambda$ | $+0.017^{***}$ (0.004) | $+0.018^{***}$ (0.004) | $+0.019^{***}$ (0.005) |
| FE de fecha | sí | sí | sí |
| N (persona-onda) | 4.065 | 4.065 | 4.065 |
| $R^2$ within | 0.383 | 0.383 | 0.383 |

La lectura: con memoria que descuenta el pasado el resultado no se debilita — se afirma ($p < 10^{-4}$ en las tres). Vale el contraste con el termómetro estándar (Anexo A, Tabla A4): allí las mismas especificaciones rozaban apenas la significancia ($p \approx .04$--$.08$); con el régimen homogéneo, la señal es nítida. El termómetro importaba.

Dos cautelas para cerrar. Primera, la de siempre: esto es un panel observacional con red elegida por los propios actores — la homofilia latente (elegir co-firmantes por afinidades no observadas que también predicen el movimiento) no es descartable por diseño en ningún estudio de este tipo, y por eso hablamos de un *componente de influencia* que sobrevive los tests disponibles, no de causalidad certificada. Segunda, la magnitud: $+0.02$ por onda es un acomodo — cerrar 2% de la distancia al vecindario entre informes — no una conversión; la reversión a la media ($\hat\beta \approx -0.7$) sigue siendo, por lejos, la fuerza dominante del movimiento de posiciones.

# Anexo C. RQ2b: la ruta original (FE de votación y permutación)

*Este anexo conserva el análisis original de la defección: el modelo con efectos fijos de persona y votación, el benchmark de permutación, los modelos rezagados y la partición por atributos del emisor. La sección 4.2 del cuerpo principal lo supersede con el modelo de efectos fijos bloque × votación y la marginalidad como covariable.*

La versión para la abuela primero. En cada votación, casi todos los convencionales votan igual que su lista — el libreto se respeta el 92% de las veces. Pero a veces alguien se sale del libreto. La pregunta: cuando alguien se sale, ¿se sale solo, o se sale acompañado de la gente con la que escribió iniciativas al comienzo? Y si acompañado — ¿es de verdad por esos lazos, o es casualidad de votaciones que dividen a todos?

Las definiciones, una a una. Para el convencional $i$ y la votación $v$: la defección es $D_{iv} = 1$ si $i$ votó distinto de la mayoría de su lista en $v$ (y 0 si votó con ella); ocurre en el 7.9% de los casos. La exposición a defectores es la fracción ponderada de los co-firmantes de $i$ que defeccionaron en esa misma votación:

$$X_{iv} = \frac{\sum_{j \neq i} w_{ij}\, D_{jv}}{\sum_{j \neq i} w_{ij}},$$

donde $w_{ij}$ es el peso de co-firma de la red génesis (cuántas iniciativas firmaron juntos $i$ y $j$). El modelo de regresión estimado es un logit con dos familias de efectos fijos:

$$\Pr(D_{iv} = 1) = \Lambda\big(\eta_i + \mu_v + \phi\, X_{iv}\big),$$

donde $\Lambda$ es la función logística, $\eta_i$ absorbe la propensión individual a rebelarse (hay personalidades díscolas), $\mu_v$ absorbe la votación (hay votaciones que rompen a todo el mundo), y $\phi$ es el parámetro de interés: ¿defecciono más cuando defeccionan los míos? Errores agrupados por convencional; 374.047 observaciones en la era de votaciones de normas.

El problema es que $\phi$ crudo exagera: si una votación parte a mi lista en dos, varios defeccionamos a la vez aunque no nos conozcamos. El contrafactual duro: barajamos los nombres de los defectores dentro de cada lista y votación — manteniendo exactamente cuántos defeccionaron en cada una — y re-estimamos 200 veces. Todo lo mecánico sobrevive al barajado; solo muere el alineamiento con la red. Y el chequeo adicional contra una historia alternativa: "defeccionamos juntos porque somos de la misma comisión y conocemos el artículo en tabla" — separamos la exposición según si el co-firmante es de mi comisión o de otra, controlando además la tasa de defección de mi comisión en esa votación ($C_{iv}$, la fracción de miembros de mi comisión que defeccionó, sin contarme).

**Tabla C1 — Co-defección: exposición a defectores en la red de co-firma.**

| Modelo | Variable | Coef. | EE | $p$ |
|:---|:---|:-:|:-:|:-:|
| Principal | Exposición a defectores ($\phi$) | $+11.21$ | 0.52 | $<10^{-100}$ |
| Benchmark permutado (200 réplicas) | $\phi$ esperado por mecánica | $6.02$ [p95: $6.08$] | — | $< 0.005$ |
| Período completo (robustez) | $\phi$ | $+11.06$ | 0.47 | $<10^{-121}$ |
| Split por comisión | Exposición co-firmantes de otra comisión | $+8.67$ | 0.46 | $<10^{-15}$ |
| | Exposición co-firmantes de mi comisión | $+2.99$ | 0.32 | $<10^{-15}$ |
| | Tasa de defección de mi comisión ($C_{iv}$) | $-3.01$ | 0.45 | $<10^{-10}$ |
| Rezagada: votación anterior (sola) | Exposición a defectores en $v-1$ | $+2.98$ | 0.17 | $<10^{-65}$ |
| Horse race contemporánea + rezagada | Exposición contemporánea ($\phi$) | $+11.08$ | 0.52 | $<10^{-100}$ |
| | Exposición en $v-1$ | $+0.72$ | 0.11 | $<10^{-11}$ |
| Rezagada: día anterior de Pleno | Exposición del día anterior | $-0.10$ | 0.30 | $0.75$ |

Lectura: la mitad del efecto crudo era mecánica de bloques ($11.2$ observado contra $6.0$ del mundo barajado), pero lo que sobra es enorme y real. Y la historia de "compartir sala con el artículo" queda descartada: la co-defección viaja más fuerte por los co-firmantes de *otras* comisiones que por los de la propia, y la tasa de defección de mi comisión, lejos de arrastrarme, tiene signo negativo. En una frase: la red no cambia lo que piensas (4.1), pero cuando llega el momento de desmarcarse del bloque, no te desmarcas solo — te desmarcas con los tuyos.

¿Por qué habría de creerse que la defección de mis co-firmantes *en esta misma votación* me hace defeccionar a mí? La pregunta merece literatura, y la literatura tiene dos estantes. El estante a favor parte con la teoría clásica de las señales (*cue-taking*): un legislador no puede estudiar cada votación, así que decide mirando a colegas en los que confía (Matthews y Stimson, *Yeas and Nays*, 1975) — y si mis socios de escritura rompen con el bloque en esta votación, esa es exactamente la señal que miraría. La evidencia moderna respalda que la cercanía transmite votos: compañeros de escritorio en la asamblea de California votan más parecido (Masket, *QJPS* 2008); en el Parlamento Europeo, donde el asiento se asigna por orden alfabético — un experimento natural —, sentarse junto a un colega de partido reduce las discrepancias de voto, y el efecto *persiste* cuando ya no se sientan juntos (Harmon, Fisman y Kamenica, *AEJ: Applied* 2019); y un experimento de campo real muestra que informar a un legislador contagia el copatrocinio de sus vecinos de oficina (Zelizer, *APSR* 2019). El copatrocinio como lazo significativo viene de Fowler (*Political Analysis* 2006) y Kirkland (*JOP* 2011).

El estante en contra es igual de serio, y hay que decirlo con todas sus letras. Manski (*REStud* 1993) mostró que regresionar mi conducta sobre la conducta *simultánea* de mi grupo no identifica influencia: mi defección está dentro de la de ellos y la de ellos dentro de la mía (el "problema del reflejo"). Angrist (*Labour Economics* 2014) agrega que el coeficiente de un promedio de pares es casi una correlación intraclase disfrazada — por eso NO leemos el $11.2$ como magnitud causal, sino que reportamos el *exceso* sobre el mundo barajado ($11.2$ contra $6.0$), que es la comparación que Angrist exige y la permutación construye. Shalizi y Thomas (*SMR* 2011) señalan el confundidor que ninguna permutación arregla: si los lazos se forman por parecidos no observados, los parecidos — no el lazo — pueden producir la co-defección; ese es el residuo honesto de esta sección. Y Rogowski y Sinclair (*Political Analysis* 2012), usando la lotería de oficinas del Congreso — identificación limpia de verdad —, encuentran efecto *cero* de la proximidad: recordatorio de que correlaciones observacionales pueden evaporarse.

¿Y si miramos el pasado en vez del mismo instante? Los modelos rezagados (filas inferiores de la Tabla C1) rompen la simultaneidad de Manski: la defección de mis co-firmantes en la votación *anterior* predice la mía sola ($+2.98$), y en el horse race con la contemporánea, la contemporánea domina ($+11.1$) pero el rezago sobrevive ($+0.72$). El eco muere rápido: la exposición del *día anterior* de Pleno ya no predice nada. La lectura conjunta: coordinación de mismo momento sobre todo (consistente con señales dentro de la sesión), con un eco corto real — no contagio duradero. Dos cautelas de la propia literatura: los rezagos tampoco curan la homofilia latente (Lyons, *Statistics, Politics, and Policy* 2011, sobre los estudios de contagio de Christakis-Fowler; Aral, Muchnik y Sundararajan, *PNAS* 2009, muestran que el rezago ingenuo sobreestima varias veces), y una votación y la anterior pueden ser del mismo paquete temático. Por eso el titular de la sección se sostiene en su versión modesta y defendible: *la defección se agrupa por las líneas de la red de co-firma, mucho más allá de lo mecánico*; influencia es la interpretación natural, homofilia fina la alternativa que no podemos descartar.

¿Y *quién* transmite? La exposición trata a todos los vecinos por igual; partirla por atributo del emisor pregunta si hay contagiadores especiales. Para cada atributo $a$ separamos $E^{a}_{iv}$ (exposición a defectores vecinos *con* el atributo) de $E^{\neg a}_{iv}$ (sin él) y estimamos ambos canales juntos. El resultado va en contra de la hipótesis de los emisores de élite: los abogados transmiten exactamente igual que los no abogados ($\phi = +5.8$ contra $+6.0$, diferencia nula — el tercer nulo de los abogados en este estudio, ahora como emisores); los posgraduados transmiten *menos* que el resto ($+4.3$ contra $+7.0$, $p = .003$); y los experimentados, mucho menos ($+2.6$ contra $+9.3$, $p < .001$). La co-defección viaja por los pares *novatos* — la mayoría nueva se mueve junta; la vieja guardia no arrastra a nadie. (Misma cautela de siempre: es clustering direccional por canal, no influencia causal; y los emisores con experiencia son solo 35, así que su canal se mide con menos precisión.)
