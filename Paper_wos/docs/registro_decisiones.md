# Registro de decisiones del corpus de Web of Science

Actualización del 3 de diciembre de 2026. Documento de trabajo para reproducir la construcción del corpus, distinguir los criterios de búsqueda de los criterios de inclusión y rastrear las decisiones de revisión por UT.

## 1. Qué producción describe el estudio

El estudio describe publicaciones de ciencias sociales que usan un diseño experimental y tienen al menos una afiliación institucional en uno de los 14 países latinoamericanos de la búsqueda. La unidad es la publicación identificada por su UT de Web of Science. Una publicación puede pertenecer a varias disciplinas, familias de diseño y geografías de afiliación. La afiliación indica dónde está vinculada una persona autora. La sede del experimento y la nacionalidad de sus autores son dimensiones distintas.

El criterio metodológico es el **uso de un diseño experimental pertinente al estudio**. Se verifica qué factor, estímulo, producto, perfil, procedimiento o intervención se varió deliberadamente, cuáles fueron las condiciones de comparación y qué se midió. Esto admite pruebas de productos, procesos, decisiones y herramientas en economía, marketing y gestión, además de experimentos en otras ciencias sociales. La aleatorización es evidencia importante cuando se reporta. También se pueden documentar diseños por perfiles factoriales, medidas repetidas u otras comparaciones experimentales planificadas.

La pertinencia disciplinaria se evalúa por la pregunta y el diseño. Variar atributos de tomates o ganado para medir preferencias de compra o producción puede aportar evidencia de ciencias sociales. Medir únicamente solubilidad o permeabilidad de una película de almidón corresponde a tecnología de alimentos, aunque la revista tenga una categoría interdisciplinaria de WoS. El equipo había excluido dos registros de ese trabajo de películas, además duplicados entre sí.

Una publicación con un diseño mixto puede entrar si contiene un componente experimental relevante. Un seguimiento puede entrar si analiza el contraste asignado en el experimento original. Las revisiones, la mera mención de un experimento, los modelos teóricos, las simulaciones de desempeño de algoritmos, los estudios observacionales y los estudios exclusivamente naturales o cuasiexperimentales se excluyeron conforme a las instrucciones de revisión. Se registran aparte las dudas sobre reanálisis de datos experimentales de terceros y sobre los límites disciplinarios.

## 2. Cómo se ejecutaron las consultas

La fuente es el documento original «Pasos que seguimos para búsqueda en WoS», identificado también como QUERIES, y el [registro de reexportaciones regionales](regional_series_search_record.md). Se trabajó en la Colección Principal de Web of Science con fecha de publicación entre **1990-01-01 y 2026-07-01**. Se aplicaron los filtros de interfaz `Article` y `Early Access`. Los años se tabularon después como `Publication Years`. Las cláusulas de búsqueda documentadas se reproducen al final.

- **Consulta común `TS AND WC`.** `TS` identifica el vocabulario de diseños experimentales. `WC` limita a categorías bibliográficas de ciencias sociales. El registro original consigna 26.446 resultados para el cruce común antes de agregar afiliación o mención geográfica. Los términos recuperan candidatos y la clasificación posterior comprueba los casos dudosos.
- **Vía por afiliación `TS AND WC AND CU(LatAm)`.** La condición `CU` exige un país de afiliación incluido. La nota de búsqueda anotó **713** resultados después del cruce y **2.182.697** para el paso geográfico registrado por separado. Los TXT originales efectivamente procesados contienen **716 UT únicas**. La causa de la diferencia de tres registros sigue pendiente. El total del paso geográfico por separado queda como dato histórico de búsqueda.
- **Vía por mención geográfica `TS AND WC AND (TI OR AB OR AK)`.** El bloque geográfico busca nombres, gentilicios y variantes regionales en el título, el resumen o las palabras clave de autor. Se obtuvieron **839 UT únicas**. La nota llamaba a esta vía «América Latina como laboratorio». En el flujo vigente es una fuente auxiliar para recuperar candidatos y verificar afiliación. La abreviatura `LAC` o un topónimo pueden recuperar menciones ambiguas. La nota original contempla una salida suplementaria sobre artículos con mención y sin afiliación; esa salida está pendiente.
- **Países incluidos.** Argentina, Bolivia, Brasil, Chile, Colombia, Costa Rica, Cuba, Ecuador, Guatemala, México, Perú, República Dominicana, Uruguay y Venezuela. El umbral operativo anotado fue de 500 publicaciones WoS en el período. Los países por debajo del corte que aparecen en la nota son Panamá (414), Honduras (312), Paraguay (309), El Salvador (283), Nicaragua (252), Haití (160), Guyana (151) y Surinam (114). El corte define elegibilidad por afiliación. El análisis de coautoría puede registrar otras procedencias.

## 3. Conciliación, curación y selección final

| Etapa | Registros | Regla |
|---|---:|---|
| Exportación por afiliación | 716 | UT única dentro de los TXT de afiliación de origen. |
| Exportación textual | 839 | UT única dentro de los TXT de mención geográfica de origen. |
| Coincidencias entre vías | 418 | UT presente en ambos conjuntos. |
| Unión de candidatos | 1.137 | 298 solo por afiliación, 421 solo por texto y 418 en ambas vías. En coincidencias se usa la fila de afiliación y se mantienen las dos marcas de procedencia durante la auditoría. |
| Bajas explícitas vigentes | 103 | Unión histórica de 44 decisiones del Excel de octubre y 66 UT del equipo, con 2 coincidencias y 5 reincorporaciones. Incluye las 19 bajas y la reincorporación de la revisión manual de diciembre de 2026. |
| Candidatos tras bajas explícitas | 1.034 | Conjunto sobre el que se comprueba el requisito de afiliación. |
| Candidatos que no pasan la comprobación geográfica | 414 | Sin una dirección válida en los países elegibles según C1 original complementado. |
| Base oficial | 620 | 619 procedentes de la vía por afiliación y 1 recuperado solo desde la vía textual. |
| Corpus analítico 1995–2025 | 556 | Primer registro elegible en 1997. Los conteos anuales usan el año de publicación. |
| Registros de 2026 | 64 | Se conservan en la base oficial. El período de análisis excluye ese año incompleto. |

Se aplicaron las correcciones de `base_octubre.xlsx` por UT. Un resumen manual no vacío se usa en el campo analítico `AB`. Las direcciones e instituciones se complementan con las entradas manuales y se mantienen por separado `C1_original`, `C3_original` y los campos curados. El chequeo posterior de Tania agrega o reemplaza afiliaciones en posiciones de autor verificadas por UT y nombre y registra las correcciones de correspondencia en `RP`.

Para el filtro de los 14 países, el script extrae el último segmento de país de cada dirección de `C1`. El cotejo por segmento evita interpretar `New Mexico, USA` como México. Se verifican cinco falsos positivos conocidos. El registro `WOS:001488694300001`, recuperado desde la búsqueda textual, se conserva por su afiliación argentina documentada. La base final verifica UT única, DOI y títulos exactos no duplicados, títulos y años presentes, cobertura de texto y consistencia del mapa autor–afiliación.

En descriptivos se recuperan los vínculos `[autor] dirección` de los TXT originales para las UT de la base oficial. Una dirección puede corresponder a varios autores y un autor puede tener varias direcciones. Las asignaciones manuales verificadas tienen prioridad en el mapa individual. Si hay un solo autor, una dirección sin corchetes es atribuible por descarte. El conteo por país del artículo usa las direcciones verificadas a nivel publicación, mientras que la primera autoría y la base larga usan los vínculos a nivel autor. La base de 620 tiene 2.249 filas autor–artículo y seis casos de autores independientes documentados. Los nombres se normalizan de forma conservadora para el conteo. Las grafías completas distintas requieren evidencia adicional para fusionarse.

### Resúmenes y palabras clave

Los 620 registros tienen resumen. De ellos, 617 tienen palabras clave analíticas. En 511 casos se usó DE original, en 11 se usó DE_manual y en 95 se usó KW_Merged. En los 95 casos de respaldo, los términos coinciden con los primeros diez de ID (Keywords Plus), o con todos si hay menos de diez. Tres UT carecen de palabras clave en los TXT originales: WOS:000072096700001, WOS:000328740000010 y WOS:001485384500030. El literal NA del importador se convirtió en dato faltante.

## 4. Revisión manual, exclusiones y reincorporaciones

El insumo de curación que lee [00_inicial.R](../code/00_inicial.R) es `data/intermediate/base_octubre.xlsx`. La devolución posterior de Isidora, `revision_isi_0312.xlsx`, se usó para cotejar las recomendaciones, sin reemplazar el Excel de octubre como insumo del script. Las decisiones adoptadas quedaron registradas por UT en `exclusiones_equipo`, `papers_reincorporar` y `des_exp_manual`. Las 35 propuestas de exclusión de su hoja de métodos están en el conjunto de bajas vigentes, las cinco codificaciones positivas se mantienen y el caso que dejó abierto se conserva con la clasificación descrita abajo. Las causas incluyen duplicados bibliográficos, reseñas y síntesis, artículos fuera del alcance de ciencias sociales y estudios sin el diseño experimental requerido. Se retiene una sola versión cuando hay dos registros de una misma publicación. El apéndice de este documento reúne las bajas vigentes por UT y sus motivos de origen.

La devolución de Isidora contenía **41 casos residuales**. Tres de los 35 marcados `no` ya habían salido en una depuración anterior. Entre los **38** que seguían en la versión de 603 artículos, se aplicaron 32 bajas, cinco codificaciones positivas y una decisión sobre valoración contingente. La muestra de tópicos detectó además el conjoint elipsoidal, que compara algoritmos mediante simulaciones Monte Carlo. Esa baja hizo que el corpus analítico pasara de 603 a 570. Los cinco diseños confirmados fueron un conjoint, un experimento de encuesta, dos de lista y uno de laboratorio en campo. En el caso de los copagos del programa de estufas, el monto aleatorio forma parte de la oferta evaluada por los hogares. Se codificó como valoración contingente con copagos aleatorizados, dentro de la familia de encuesta. [Conjoint elipsoidal, sección 6](https://juan-pablo-vielma.github.io/publications/Ellipsoidal-Methods.pdf#page=22) · [Estudio de estufas](https://repositorio.udd.cl/server/api/core/bitstreams/8631cced-07ab-4cad-884b-6e92348b3228/content)

La segunda revisión corrigió el requisito anterior de que todo experimento debía realizarse «con personas». Reabrió cuatro exclusiones previas y elevó el corpus analítico de 570 a **574**. Los cuatro registros están en los TXT de afiliación y tienen una afiliación elegible. El script aplica la decisión vigente por UT y conserva los archivos de revisión de origen.

| UT | Decisión anterior | Evidencia y decisión vigente |
|---|---|---|
| `WOS:000339942800009` | Exclusión del equipo por objetivo metodológico. | **Experimento de lista.** Los autores realizaron dos experimentos propios con versiones de lista asignadas al azar en Uruguay y Honduras. Afiliación en México. [Métodos](https://sites.temple.edu/nickerson/files/2017/07/KiewietDeJonge_Nickerson.PB2014.pdf#page=9) |
| `WOS:001233364700001` | Exclusión del equipo por seguimiento y cambio tarifario exógeno. | **Campo/laboratorio.** El artículo vuelve a estimar resultados del contraste experimental de reportes de consumo, asignados aleatoriamente entre 1.311 hogares. El cambio de tarifas se analiza como componente separado. Afiliación en Chile. [Sección 2.1](https://repositorio.udd.cl/server/api/core/bitstreams/df0f4f48-466e-437d-9112-7a21a3a2e69c/content#page=3) |
| `WOS:000184588000008` | Exclusión en octubre por tratar rasgos de ganado. | **Conjoint.** Diseña perfiles para estimar preferencias de productores de Burkina Faso. Los atributos ganaderos son parte del diseño de un estudio de valoración económica. Afiliación en Uruguay. [Artículo](https://apps.worldagroforestry.org/downloads/Publications/PDFS/JA03124.pdf) |
| `WOS:000184588000010` | Exclusión en octubre por tratar recursos genéticos animales. | **Experimento de elección.** Usa perfiles de cerdos criollos para estimar preferencias y valoración de hogares productores de Yucatán. Afiliación en México. [Artículo](https://www.sciencedirect.com/science/article/abs/pii/S0921800903000958) |

### Casos que requieren una decisión adicional

- `WOS:001246758300001` sigue fuera provisionalmente. El estudio de cupones para donar sangre explota registros longitudinales de una campaña. Falta comprobar en el texto completo cómo se implementaron las condiciones y el comparador. [Artículo](https://pubmed.ncbi.nlm.nih.gov/38810507/)
- `WOS:000423043100005` sigue fuera por decisión previa de alcance. Contiene una manipulación de estímulos y tiene afiliación mexicana. Conviene decidir cómo se aplicará la frontera de psicología clínica y experimental a casos comparables. [Artículo](https://pubmed.ncbi.nlm.nih.gov/28406665/)
- `WOS:000401004400008` sigue fuera por decisión previa de alcance. Está indexado en Business y Management, tiene afiliación brasileña y reporta dos experimentos sobre un procedimiento para medir procesos de negocio. Conviene resolver si una prueba metodológica empírica de este tipo entra bajo la misma regla del experimento de lista. [Artículo](https://doi.org/10.1108/BPMJ-03-2016-0061)
- `WOS:000412853800003` aplica un estimador a dos conjuntos reales de conjoint cedidos por terceros y a datos simulados. Mantiene la baja previa hasta resolver cómo tratar artículos dedicados a validar estimadores con datos experimentales preexistentes. [Artículo](https://www.dii.uchile.cl/~rmontoya/papers/SVM_JORS.pdf)
- *Supporting the Iron Fist* sí es un experimento de encuesta. El artículo de Krause es `WOS:000331604200013` y en los TXT figura con afiliaciones estadounidenses. `WOS:000331604200005` corresponde al registro distinto asociado a Roberts y quedó excluido. El lugar del estudio, Guatemala, no satisface por sí solo el requisito de afiliación. [Artículo de Krause](https://doi.org/10.1111/j.1548-2456.2014.00224.x)

## 5. Áreas y familias de diseño

### Áreas disciplinarias

El `WC` que sirvió para recuperar los registros y el mapa analítico de categorías cumplen funciones distintas. El mapa conserva `WC` original y permite asignar varias áreas a un mismo artículo. Economía agrega *Agricultural Economics & Policy* y *Economics & Policy* a *Economics*. Gestión y negocios comprende *Management*, *Business*, *Business, Finance*, *Operations Research & Management Science* y *Management Science*. Ciencia política reúne *Political Science*, *International Relations* y *Public Administration*. Psicología reúne las 11 categorías del bloque original. Sociología corresponde a *Sociology*. El área disciplinaria *Other* incluye las otras 12 categorías sociales explícitas y las categorías acompañantes sin equivalencia en el mapa. El campo `core_area_mapping_status` distingue si hubo arrastre a *Other* por una categoría sin correspondencia explícita.

### Reglas de identificación de diseños

[00_inicial.R](../code/00_inicial.R) concatena título, resumen y palabras clave seleccionadas para buscar expresiones específicas mediante patrones. Si hay un método informativo, se suprimen etiquetas generales y la etiqueta `Online experiment` como modalidad redundante. Si falta un método específico se intenta, en orden, `Online experiment`, `Experimental methods` y `Other experimental design`. Las codificaciones manuales se aplican por UT y sustituyen las etiquetas genéricas. Se conserva Online experiment además de Laboratory experiment en dos artículos con ambos componentes. Una mención aislada a «experimental» o «randomized» no basta para identificar un diseño. El diccionario sigue siendo un procedimiento asistido por texto. La revisión residual no estima por sí sola la precisión ni la exhaustividad de los artículos que recibieron una familia automáticamente.

**Cambio de diciembre de 2026: palabras clave usadas para clasificar diseños.** Desde la auditoría externa, el clasificador busca solo en título, resumen y palabras clave de autor (`DE` o `DE_manual`). Antes usaba `keywords_analisis`, que, cuando falta `DE`, recurre a Keywords Plus (`KW_Merged`). Keywords Plus se generan a partir de los títulos de las referencias citadas y no describen el artículo. Con esa fuente, 16 artículos recibieron etiquetas de diseño. Entre ellos había una revisión de literatura (WOS:000709341000002) y tres estudios observacionales (WOS:000695794700001, WOS:001080797400010, WOS:001541599500001) codificados como *Field experiment*. Al quitar Keywords Plus, cinco artículos con asignación aleatoria descrita en el resumen perdían su única etiqueta. Se codificaron a mano por UT (WOS:000429600800004, WOS:001230700200002, WOS:001252467200001, WOS:001352536300001 y WOS:000354033600002). `keywords_analisis` se mantiene sin cambios para el modelo de tópicos y los descriptivos. Los artículos que quedaron sin diseño elegible se resolvieron en la revisión manual descrita abajo.

**Revisión manual de la auditoría (diciembre de 2026).** La auditoría reunió en una planilla los 72 artículos que requerían revisión humana: sin diseño elegible, familia dudosa, regla de elegibilidad pendiente, solo *Online experiment*, categoría WoS recuperada por coincidencia de palabra (p. ej. *Agricultural Economics & Policy*), etiquetas manuales nuevas y cuatro exclusiones a reconsiderar. Para cada artículo mostraba las disciplinas del query, todas sus core areas, el diseño codificado y todas sus familias. El equipo completó la planilla, guardada en `docs/revision_manual_auditoria.xlsx`. Resultado: 19 bajas del corpus, una reincorporación (WOS:000294411700004, experimento de elección con productores y afiliación en México), 3 exclusiones previas que se mantienen y 49 artículos que se conservan. Cinco artículos que solo tenían *Online experiment* pasaron a *Factorial experiment/survey* y WOS:000252981900030 pasó de *Conjoint* a *Choice experiment*; los demás conservan su diseño y su familia. Los artículos recuperados por coincidencia de palabra se mantuvieron salvo una revisión de literatura. Las decisiones se aplican por UT en [00_inicial.R](../code/00_inicial.R) (`exclusiones_equipo`, `papers_reincorporar`, `des_exp_manual` y `des_exp_reemplazo`) y [08_revision_manual.R](../code/08_revision_manual.R) comprueba, contra la planilla, que cada una quedó aplicada y que ningún artículo del corpus queda sin familia. El corpus analítico pasó de 574 a **556** artículos. El mapa de core areas está en [mapa_core_area.R](../code/mapa_core_area.R).

**Exclusión de 2026 en todos los conteos.** La base oficial conserva 620 artículos como registro de lo que devolvió la búsqueda, pero el análisis cubre solo 1995–2025. Los scripts 05, 06, 07, 07_figuras y 08 filtran 2026 al cargar la base, de modo que esos 64 artículos no entran en descriptivos, tópicos, tablas, numeradores ni denominadores.

En la revisión de la etiqueta Online experiment se verificaron ocho UT. WOS:000617183000001 y WOS:001270681900001 pasaron a encuesta. WOS:001033075900001 se codificó como factorial. WOS:001128266600001 y WOS:001366644200001 conservaron su componente en línea y añadieron laboratorio. WOS:000926252100001, WOS:001475174400002 y WOS:001073107300001 se codificaron como juegos experimentales.

| Familia | Etiquetas específicas agrupadas | Qué distingue la familia |
|---|---|---|
| Experimentos de encuesta | Survey experiment, Vignette experiment/survey, Factorial experiment/survey, List experiment, Online experiment, Contingent valuation (randomized bids) | Cambios planificados en cuestionarios, estímulos o escenarios. La valoración contingente con copagos asignados conserva su etiqueta específica. |
| Intervenciones de campo o laboratorio | Field experiment, Lab-in-the-field experiment, Laboratory experiment, Experimental game, Controlled experiment, Randomized field intervention | Intervenciones, tareas o manipulaciones ejecutadas en campo, laboratorio o entornos controlados. |
| Diseños conjoint o de elección | Conjoint, Choice experiment | Comparación o evaluación de perfiles configurados variando atributos. |
| Diseños de auditoría o correspondencia | Audit study, Correspondence experiment/audit, Resume/CV audit | Envío o presentación de perfiles, solicitudes o correspondencia con características manipuladas. |

[07_resultados_paper.R](../code/07_resultados_paper.R) hace el cruce exacto entre las etiquetas específicas y las cuatro familias. Cuenta una vez cada par UT–familia y una vez cada UT–disciplina–familia. Una publicación de campo aleatorizada con ambas etiquetas detalladas cuenta una sola vez en la familia campo/laboratorio. La Tabla 5 divide cada celda por el total de publicaciones de esa disciplina, por lo que los porcentajes de sus familias pueden sumar más de 100%. La Figura 4 muestra conteos por período y familia. `Other/not classified` es un estado residual a nivel método y es distinto de `Other` a nivel disciplina. El residual queda documentado en la auditoría de la Tabla 5.

## 6. Comparación regional y resultados temáticos

Las series nacionales y regionales de referencia son conteos de WoS. El denominador usa `WC AND CU` y el numerador importado de Estados Unidos y Europa usa `TS AND WC AND CU`. El numerador latinoamericano de la Tabla 2 y la Figura 2 se vuelve a calcular desde la base curada. Estados Unidos y Europa disponen de totales de búsqueda, sin una criba artículo por artículo equivalente a la latinoamericana. Se reportan cifras absolutas junto con tasas por 1.000. Una publicación se cuenta una vez dentro de cada consulta regional combinada y puede aparecer en varias regiones. Por disciplina, la Figura 3 suma exportaciones de producción general por país, de modo que el denominador puede contar más de una vez publicaciones con coafiliación en distintos países. El numerador cuenta una UT una vez por disciplina.

Las series europea general y experimental y la estadounidense experimental se reexportaron el 25 de noviembre de 2026. La lista europea se introduce con términos de WoS, desglosa las cuatro naciones del Reino Unido e incluye `Turkey` y `Turkiye`. La validación de que el umbral de 500 reproduce todos los términos de la lista sigue pendiente. Los denominadores generales de Estados Unidos y América Latina proceden de exportaciones anteriores. Falta repetirlos en una misma fecha y comprobar el salto latinoamericano de 2021, incluido un contraste restringido a SSCI. El [registro regional](regional_series_search_record.md) conserva el historial de reemplazos y los totales de su ronda de exportación.

La Figura 2 y la Tabla 2 reconstruyen el numerador de América Latina desde los 556 registros de la base oficial dentro del período analítico. El TXT histórico [latam_exp.txt](../data/raw/experimental/latam_exp.txt) se conserva como referencia y queda fuera del cálculo vigente.

Para colaboración y primera autoría, el script 07 usa 41 nombres europeos normalizados a partir de los 45 términos de la consulta regional. Agrupa Inglaterra, Escocia, Gales e Irlanda del Norte en United Kingdom y unifica Turkey y Turkiye. La Figura 5 clasifica cada artículo por las regiones presentes entre sus afiliaciones. Una afiliación múltiple de la misma persona puede contribuir a esa clasificación. En la Figura 6 se da prioridad a América Latina cuando el primer autor declara afiliaciones en distintas regiones.

El modelo de tópicos se estima **después de definir el corpus**. Usa título y resumen como texto principal y añade palabras clave en una estimación de sensibilidad. Se mantienen las reglas previas de términos compuestos, stopwords y normalización, con un mínimo de tres documentos por término. LDA se ajusta con muestreo de Gibbs. Se comparan `k = 4–10` y cinco semillas por alternativa con perplejidad de validación, coherencia UMass, exclusividad y estabilidad. La partición se genera con semilla fija para cada corpus. Al cambiar sus UT puede cambiar la partición y el vocabulario elegible, aunque se mantengan los parámetros. El valor de `k` y la lectura de tópicos pertenecen a una versión concreta del corpus.

La comparación disciplinaria usa el promedio de `gamma` y, como complemento, el número de artículos en que cada tópico es dominante. `Beta` describe la probabilidad de un término dentro de un tópico. La lectura cualitativa usa tres artículos distintos por tópico dominante: los dos con mayor gamma y el de menor gamma como caso fronterizo. Los temas se mantienen numerados mientras el equipo valida su interpretación. Una apariencia atípica en un tópico puede motivar la lectura de un artículo. La elegibilidad se determina por el diseño y el alcance ya establecidos.

En la corrida con el corpus de 556 artículos (revisión manual de diciembre de 2026), las soluciones en orden de preferencia fueron 7 (14), 10 (14), 6 (15), 4 (16), 9 (16), 8 (18), 5 (19), con la suma de rangos entre paréntesis. El empate entre siete y diez tópicos se resolvió a favor de siete por parsimonia. Con el corpus anterior de 574 artículos la solución elegida era de cuatro tópicos; la lectura e interpretación de los tópicos debe revisarse para la nueva solución. La solución sigue siendo exploratoria. La Tabla 2 registra 556 publicaciones experimentales latinoamericanas sobre 155.258 publicaciones generales (3,58 por 1.000).

## 7. Reproducción y verificaciones pendientes

Ejecutar desde la raíz del repositorio `00_inicial.R`, `05_descriptivos_bibliometricos.R`, `06_topic_model_exploratorio.R`, `07_resultados_paper.R`, `07_figuras.R` y `08_revision_manual.R`. Las primeras etapas producen la base oficial y los resultados de autoría y tópicos. Los scripts 07 reconstruyen las tablas y figuras desde esos insumos. El [borrador compartido](draft_current.md) contiene la versión de escritura del equipo. La sección 3 de este registro reúne los conteos para la Tabla 1. La [Figura 1](../outputs/figures/figure1_corpus_selection.png) la dibuja [07_figuras.R](../code/07_figuras.R) con los conteos que 00 guarda en `data/intermediate/flujo_seleccion.rds`.

Pendientes para el manuscrito

1. Conciliar los 713 registros anotados con las 716 UT exportadas. Conservar el historial de búsqueda sin reemplazar un número histórico por el otro.
2. Resolver los casos fronterizos de alcance y registrar cada decisión por UT antes de congelar la base.
3. Si se quiere comunicar precisión, exhaustividad o acuerdo de la clasificación, verificarlo con una muestra de artículos ya clasificados y un protocolo independiente.
4. Armonizar las descargas regionales y probar el papel de ESCI. La incorporación de ESCI en 2015 y la presencia de registros ESCI en el corpus son observaciones distintas.
5. Comparar la solución temática preferida con alternativas usando el corpus congelado, los mismos textos, vocabulario, partición y semillas. Validar nombres mediante lectura del equipo.

## Apéndice A. Cláusulas originales de Web of Science

Transcripción de los bloques de la nota «Pasos que seguimos para búsqueda en WoS». Se conservan los términos repetidos y las variantes de escritura. Los filtros de fecha y tipo documental se aplicaron en la interfaz.

**Bloque común de diseños y categorías**

```
TS=("field experiment*" OR "survey experiment*" OR "audit stud*" OR "correspondence experiment*" OR "correspondence audit*" OR "conjoint experiment*" OR "conjoint analy*" OR "conjoint stud*" OR "correspondence test*" OR "list experiment*" OR "factorial experiment*" OR "factorial survey*" OR "vignette experiment*" OR "vignette survey*" OR "correspondence test*" OR "resume audit*" OR "CV audit*" OR "résumé audit*" OR "choice experiment" OR "conjoint study" OR "online experiment" ) AND WC=("Education & Educational Research" OR "Economics" OR "Management" OR "Political Science" OR "Business" OR "Social Sciences, Interdisciplinary" OR "Communication" OR "Sociology" OR "International Relations" OR "Public Administration" OR "Urban Studies" OR "Women's Studies" OR "Social Issues" OR "Social Sciences, Mathematical Methods" OR "Family Studies" OR "Development Studies" OR "Cultural Studies" OR "Demography" OR "Social Sciences, Biomedical" OR "Psychology, Multidisciplinary" OR "Psychology, Clinical" OR "Psychology, Applied" OR "Psychology, Experimental" OR "Psychology, Developmental" OR "Psychology" OR "Psychology, Social" OR "Psychology, Educational" OR "Psychology, Psychoanalysis" OR "Psychology, Biological" OR "Psychology, Mathematical")
```

**Bloque por afiliación latinoamericana**

```
CU=(Argentina OR Bolivia OR Brazil OR Chile OR Colombia OR "Costa Rica" OR Cuba OR "Dominican Rep" OR Ecuador OR Guatemala OR Mexico OR Peru OR Uruguay OR Venezuela)
```

**Bloque de mención textual**

```
(TI=(Argentina OR Argentin*) OR AB=(Argentina OR Argentin*) OR AK=(Argentina OR Argentin*)) OR (TI=(Bolivia OR Bolivian*) OR AB=(Bolivia OR Bolivian*) OR AK=(Bolivia OR Bolivian*)) OR (TI=(Brazil OR Brazil* OR Brasil*) OR AB=(Brazil OR Brazil* OR Brasil*) OR AK=(Brazil OR Brazil* OR Brasil*)) OR (TI=(Chile OR Chilean*) OR AB=(Chile OR Chilean*) OR AK=(Chile OR Chilean*)) OR (TI=(Colombia OR Colombian*) OR AB=(Colombia OR Colombian*) OR AK=(Colombia OR Colombian*)) OR (TI=("Costa Rica" OR "Costa Rican*") OR AB=("Costa Rica" OR "Costa Rican*") OR AK=("Costa Rica" OR "Costa Rican*")) OR (TI=(Cuba OR Cuban*) OR AB=(Cuba OR Cuban*) OR AK=(Cuba OR Cuban*)) OR (TI=("Dominican Rep" OR Dominican*) OR AB=("Dominican Rep" OR Dominican*) OR AK=("Dominican Rep" OR Dominican*)) OR (TI=(Ecuador OR Ecuadorian*) OR AB=(Ecuador OR Ecuadorian*) OR AK=(Ecuador OR Ecuadorian*)) OR (TI=(Guatemala OR Guatemalan*) OR AB=(Guatemala OR Guatemalan*) OR AK=(Guatemala OR Guatemalan*)) OR (TI=(Mexico OR Mexic*) OR AB=(Mexico OR Mexic*) OR AK=(Mexico OR Mexic*)) OR (TI=(Peru OR Peruvian*) OR AB=(Peru OR Peruvian*) OR AK=(Peru OR Peruvian*)) OR (TI=(Uruguay OR Uruguayan*) OR AB=(Uruguay OR Uruguayan*) OR AK=(Uruguay OR Uruguayan*)) OR (TI=(Venezuela OR Venezuelan*) OR AB=(Venezuela OR Venezuelan*) OR AK=(Venezuela OR Venezuelan*)) OR (TI=("Latin America*" OR Latinamerican* OR "Latin American*" OR "South America*" OR Southamerican* OR "South American*" OR "Central America*" OR CentralAmerican* OR "Central American*" OR "Latin America and the Caribbean" OR LAC) OR AB=("Latin America*" OR Latinamerican* OR "Latin American*" OR "South America*" OR Southamerican* OR "South American*" OR "Central America*" OR CentralAmerican* OR "Central American*" OR "Latin America and the Caribbean" OR LAC) OR AK=("Latin America*" OR Latinamerican* OR "Latin American*" OR "South America*" OR Southamerican* OR "South American*" OR "Central America*" OR CentralAmerican* OR "Central American*" OR "Latin America and the Caribbean" OR LAC)) )
```

**Bloques de afiliación de las series regionales**

```
CU=("USA")
CU=("Albania" OR "Austria" OR "Belarus" OR "Belgium" OR "Bosnia & Herceg" OR "Bulgaria" OR "Croatia" OR "Cyprus" OR "Czech Republic" OR "Denmark" OR "England" OR "Estonia" OR "Finland" OR "France" OR "Germany" OR "Greece" OR "Hungary" OR "Iceland" OR "Ireland" OR "Italy" OR "Kosovo" OR "Latvia" OR "Lithuania" OR "Luxembourg" OR "Malta" OR "Montenegro" OR "Netherlands" OR "North Ireland" OR "North Macedonia" OR "Norway" OR "Poland" OR "Portugal" OR "Romania" OR "Russia" OR "Scotland" OR "Serbia" OR "Slovakia" OR "Slovenia" OR "Spain" OR "Sweden" OR "Switzerland" OR "Turkey" OR "Turkiye" OR "Ukraine" OR "Wales")
```

## Apéndice B. Exclusiones vigentes por UT

Los motivos se reproducen tal como están registrados en las dos fuentes de decisión. Algunos motivos de octubre conservan el lenguaje histórico de la revisión. Las cinco reincorporaciones están documentadas en la sección 4 y se retiraron del conjunto activo de exclusiones. El estado provisional del estudio de cupones también se documenta en esa sección.

| UT | Fuente | Motivo registrado |
|---|---|---|
| WOS:000182176400005 | Revision de octubre | No es ciencia social: el abstract indica que es un artículo metodológico de estadística (diseños de superficie de respuesta para experimentos industriales), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000225051100010 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000239004200006 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000242796100007 | Revisión manual dic-2026 | Revisión de literatura |
| WOS:000246451500006 | Decision del equipo | Optimizacion matematica de paquetes y precios sin prueba experimental empirica |
| WOS:000268824100005 | Revision de octubre | No corresponde principalmente a Ciencias Sociales. Aunque usa un experimento de elección con productores, su objeto central son componentes de la agrobiodiversidad del maíz (riqueza de variedades, razas criollas, maíz transgénico); corresponde a ciencias agrícolas/zootecnia (recursos genéticos), no a fenómenos sociales. Mismo tipo que los ejemplos señalados por la profesora (filas 7 y 8). |
| WOS:000271116400042 | Revision de octubre | No es ciencia social: el abstract indica que es un estudio de ingeniería de producción (capacidad de respuesta de un sistema productivo de la industria del vestuario), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000276604000009 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000292803300004 | Decision del equipo | Discusion metodologica y etica de experimentos previos; sin prueba experimental propia |
| WOS:000305450900002 | Revision de octubre | No es ciencia social: el abstract indica que es un artículo metodológico de estadística (análisis de factoriales sin réplica en experimentos industriales), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000310753400003 | Decision del equipo | Revision de topicos: estudio etnografico y de elicitacion fuera del alcance |
| WOS:000331604200005 | Decision del equipo | Resena de Roberts |
| WOS:000333012500009 | Revision de octubre | No es ciencia social: el abstract indica que es un artículo metodológico de estadística (análisis bayesiano de experimentos pequeños sin réplica, ingeniería de calidad), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000348908100009 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos no-humanos (avispas; biología/comportamiento animal), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000351798300010 | Revisión manual dic-2026 | Modelo de simulación con resultados de experimentos previos |
| WOS:000359503000010 | Revision de octubre | Estudio de biología evolutiva y comportamiento animal. Analiza selección sexual y comunicación acústica en una especie de rana (Pleurodema thaul), sin abordar fenómenos sociales humanos. |
| WOS:000362620800024 | Revisión manual dic-2026 | Estimador para conjoint validado con simulaciones |
| WOS:000375165500010 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000389549900004 | Decision del equipo | Marco de reconciliacion aplicado a una encuesta observacional |
| WOS:000393009300010 | Decision del equipo | Experimento natural con actas electorales y presencia de fiscales no asignada por el equipo |
| WOS:000401004400008 | Revision de octubre | No es ciencia social: propone una técnica de medición del tamaño de procesos de negocio (ingeniería de software, Function Point Analysis); los experimentos solo validan la técnica. |
| WOS:000401941600010 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000411345100010 | Decision del equipo | Estudio de caso de juntas comunales; comparacion cualitativa |
| WOS:000412853800003 | Decision del equipo | Revision de topicos: comparacion metodologica de estimadores |
| WOS:000412957000002 | Decision del equipo | Mismo titulo publicado dos veces (vol. 94, DOI ...02.002, y vol. 99, DOI ...06.006). Ambos tienen solo afiliaciones suizas: ninguno entra a la base oficial por el filtro de afiliacion; la exclusion del vol. 99 no tiene efecto sobre las cifras |
| WOS:000417488800004 | Decision del equipo | Revision sistematica y metaanalisis de estudios existentes |
| WOS:000423043100005 | Decision del equipo | Diseno experimental fuera del interes del paper |
| WOS:000427339200019 | Decision del equipo | Encuestas y votos del plebiscito; exposicion televisiva observada |
| WOS:000436226100023 | Decision del equipo | Diferencias en diferencias con ventas inmobiliarias antes y despues del 11-S |
| WOS:000438833700008 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000444226700003 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000452570200027 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000460656200008 | Decision del equipo | Revision de literatura sobre barreras al ahorro formal |
| WOS:000465454600002 | Decision del equipo | Conjoint elipsoidal: seccion 6 compara algoritmos mediante simulaciones Monte Carlo |
| WOS:000470279500002 | Revisión manual dic-2026 | Elicitación de preferencias sin grupos de tratamiento |
| WOS:000470874800005 | Decision del equipo | Analisis multinivel de encuesta observacional del Barometro de las Americas |
| WOS:000474291300020 | Revisión manual dic-2026 | Artículo metodológico sobre re-aleatorización sin experimento propio |
| WOS:000475161700001 | Decision del equipo | Analisis de datos electorales cubanos sin condiciones asignadas |
| WOS:000494206000001 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000506893100001 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000514707400001 | Revisión manual dic-2026 | Entrevistas y encuesta; no describe un diseño conjoint |
| WOS:000531026900004 | Decision del equipo | Panel de hogares y focalizacion observada de subsidios en Malawi |
| WOS:000570072200001 | Decision del equipo | Comparaciones anidadas y encuesta a lideres; sin manipulacion |
| WOS:000587843800022 | Decision del equipo | Prediccion de irregularidades en datos administrativos de contratacion |
| WOS:000594811500001 | Decision del equipo | Desarrollo y validacion psicometrica de escala; sin condiciones asignadas |
| WOS:000611791600003 | Decision del equipo | Descripcion de encuesta panel; cita experimentos de lista ajenos |
| WOS:000630303500001 | Revisión manual dic-2026 | Reanaliza estudios conjoint existentes, no realiza uno |
| WOS:000651240800001 | Revisión manual dic-2026 | Experimento natural con datos administrativos; sin condiciones asignadas |
| WOS:000652452300004 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000661231200005 | Revision de octubre | No corresponde a Ciencias Sociales. El estudio desarrolla una herramienta computacional para analizar datos de tráfico marítimo y seguridad de navegación mediante trayectorias AIS. Su foco principal es el análisis técnico y espacial de datos, no el estudio de fenómenos sociales o del comportamiento humano como objeto central. |
| WOS:000695794700001 | Revisión manual dic-2026 | Análisis correlacional de auditorías municipales; sin experimento |
| WOS:000696730300001 | Revision de octubre | No corresponde principalmente a Ciencias Sociales. Aunque usa un experimento de elección con productores, su objeto central son la selección y diversificación de variedades de frijol como adaptación agronómica al clima; corresponde a ciencias agrícolas/zootecnia (recursos genéticos), no a fenómenos sociales. Mismo tipo que los ejemplos señalados por la profesora (filas 7 y 8). |
| WOS:000700970800001 | Decision del equipo | Modelo teorico de equilibrio general sin prueba experimental empirica |
| WOS:000709341000002 | Revisión manual dic-2026 | Revisión narrativa, fuera de ciencias sociales y sin experimento |
| WOS:000711979500006 | Decision del equipo | Analisis descriptivo de representacion en la profesion economica |
| WOS:000718118500002 | Decision del equipo | Estudio cualitativo comparativo de grupos preexistentes expuestos a la misma pelicula |
| WOS:000768767500005 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000824502100001 | Revision de octubre | No es ciencia social: estudio de ingeniería de producción (diseño de experimentos para optimizar calidad de producto y eficiencia de procesos en la industria automotriz), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000842362000001 | Revisión manual dic-2026 | Simulación de un esquema agroambiental; fuera de ciencias sociales |
| WOS:000863317000002 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos no-humanos (libélulas; comportamiento animal), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000880403600012 | Revisión manual dic-2026 | Enfoque metodológico con datos simulados |
| WOS:000907248100001 | Revision de octubre | Revisar por la profesora: el aporte principal es un algoritmo de ruteo de entregas a domicilio con predicción de intentos de entrega; no queda claro si corresponde a ciencia social. |
| WOS:000913810000001 | Decision del equipo | Panel antes y despues de confinamiento; exposicion al shock no asignada |
| WOS:000919261400001 | Decision del equipo | Teoria y evidencia observacional sobre fraude electoral y guerras civiles |
| WOS:000921902300001 | Revision de octubre | No es ciencia social: estudio de ingeniería de producción (Lean Six Sigma/DMAIC para reducir defectos en un fabricante de autopartes), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000929883700016 | Revision de octubre | No es ciencia social: estudio técnico de clasificación de imágenes (diseño factorial sobre resolución y métodos de clasificación), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:000939734500001 | Decision del equipo | Registros laborales y cambio contractual de la empresa; experimento natural |
| WOS:001003209400004 | Revision de octubre y Decision del equipo | No corresponde a Ciencias Sociales. El estudio desarrolla y evalúa películas biodegradables para la conservación de alimentos a partir de almidón de maíz, gelatina y aceite esencial de mandarina. Su objeto y metodología corresponden a ciencia de los materiales, tecnología de alimentos e ingeniería, sin abordar fenómenos sociales como objeto central de investigación. / Gelatina y peliculas de almidon; fuera de ciencias sociales |
| WOS:001011703800001 | Revision de octubre | No es ciencia social: modelo de inferencia difusa para la criticidad de materias primas en industrias farmacéuticas (gestión de operaciones/ingeniería), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:001026726200012 | Decision del equipo | Emparejamiento observacional de establecimientos del censo agropecuario |
| WOS:001046722300023 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:001065830400001 | Revisión manual dic-2026 | Análisis de percepción, no es un experimento |
| WOS:001080797400010 | Revisión manual dic-2026 | Variación observacional de leyes de cuotas; sin experimento |
| WOS:001132184100001 | Decision del equipo | Revision de literatura sobre pagos moviles e interoperabilidad |
| WOS:001162778100001 | Revision de octubre | No corresponde a Ciencias Sociales. El estudio analiza experimentalmente las modalidades sensoriales y el comportamiento de búsqueda de alimento de larvas de anfibios, específicamente renacuajos de una especie invasora. Su objeto y metodología corresponden a la ecología, zoología y comportamiento animal, dentro de las Ciencias Naturales, y no al estudio de fenómenos sociales humanos. |
| WOS:001169669800001 | Revisión manual dic-2026 | Regresión discontinua (cuasiexperimental) |
| WOS:001172953100001 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:001197006800003 | Decision del equipo | Encuesta observacional y modelo de ecuaciones estructurales |
| WOS:001244665000002 | Revision de octubre | Revisar por la profesora: reporte de un proyecto de extensión universitaria en ingeniería geotécnica y ambiental; el componente educativo es secundario. |
| WOS:001246758300001 | Decision del equipo | Campana de transporte evaluada con registros longitudinales; pendiente verificar el comparador en texto completo |
| WOS:001325764200001 | Decision del equipo | Comparacion cuasiexperimental de composicion escolar preexistente |
| WOS:001335965800006 | Decision del equipo | Descripcion historica del mercado de remesas |
| WOS:001340585700001 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:001353397600001 | Decision del equipo | Revision sistematica sobre participacion en programas de conservacion |
| WOS:001360302300009 | Revision de octubre | No es ciencia social: el abstract indica que es una aplicación industrial de aprendizaje automático (fábrica de latas de aluminio), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:001389955400003 | Decision del equipo | Modelos observacionales de inversion con datos transnacionales |
| WOS:001414046900001 | Decision del equipo | Cruce observacional de resultados electorales y gestion de desastres |
| WOS:001425530000002 | Revision de octubre y Decision del equipo | No es ciencia social: el estudio es de ciencia de alimentos (películas de almidón con aceite esencial), no sobre decisiones, preferencias o experiencias de personas. Además es duplicado de la fila 695. / Duplicado sobre gelatina y fuera de ciencias sociales |
| WOS:001460501600003 | Decision del equipo | Modelo teorico sobre reliquidaciones tributarias sin prueba experimental empirica |
| WOS:001494264900003 | Decision del equipo | Revision de topicos: reanalisis de experimentos publicados y recomendaciones de inferencia |
| WOS:001494600800001 | Decision del equipo | Revision de topicos: analisis observacional con variables instrumentales |
| WOS:001510000000001 | Decision del equipo | Marco conceptual para futuros experimentos en turismo |
| WOS:001518615700022 | Decision del equipo | Revision de literatura sobre rendicion de cuentas sin experimento primario |
| WOS:001518770700007 | Revisión manual dic-2026 | Experimento natural (dividendo PFD de Alaska); sin condiciones asignadas |
| WOS:001534810300002 | Decision del equipo | Duplicado: excluir version del 9 de mayo y conservar la del 15 de febrero |
| WOS:001541599500001 | Revisión manual dic-2026 | Cohorte longitudinal observacional; fuera de ciencias sociales |
| WOS:001552843300002 | Revisión manual dic-2026 | Usa experimento en sentido amplio; sin condiciones comparadas |
| WOS:001658096500001 | Revisión manual dic-2026 | Participantes construyen programas de gobierno; sin condiciones comparadas |
| WOS:001707541000011 | Revision de octubre | No corresponde principalmente a Ciencias Sociales. Aunque el estudio aborda comunidades de agricultores familiares y posibles beneficios socioeconómicos, su investigación central evalúa experimentalmente procesos de fermentación, secado y calidad fisicoquímica del cacao. Por ello, corresponde principalmente a ciencias agrícolas y tecnología de alimentos, no a Ciencias Sociales. |
| WOS:A1993KW61100004 | Revision de octubre | No es ciencia social: el abstract indica que el estudio trata sobre organismos/sujetos no-humanos (biologia/ecologia/zoologia), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:A1993LL78000003 | Revision de octubre | No es ciencia social: el abstract indica que es un artículo metodológico de estadística (análisis de factoriales sin réplica en experimentos industriales), no sobre decisiones, preferencias o experiencias de personas. |
| WOS:A1996VG61100006 | Revision de octubre | Revisar por la profesora: análisis ecológico (amplitud y superposición de nicho) del uso de peces por pescadores comerciales y recreativos; el método es de ecología, aunque los sujetos son personas. |
| WOS:A1997YH90100001 | Revision de octubre | No corresponde a Ciencias Sociales. El estudio evalúa experimentalmente la tolerancia de las abejas africanizadas a bajas temperaturas, analizando su supervivencia, comportamiento y capacidad de alimentación bajo condiciones de frío. Su objeto y metodología corresponden a la biología, ecología y comportamiento animal, dentro de las Ciencias Naturales, y no al estudio de fenómenos sociales humanos. |
