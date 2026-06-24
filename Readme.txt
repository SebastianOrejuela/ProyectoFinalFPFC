Proyecto: Simulador de polarizacion en redes

Estructura:
- build.sbt: configuracion del proyecto SBT.
- src/main/scala/Comete/package.scala: medida de polarizacion comete.
- src/main/scala/Opinion/package.scala: polarizacion de agentes, grafos de influencia, actualizacion por sesgo de confirmacion, simulacion y versiones paralelas.
- src/main/scala/common/package.scala: utilidades de paralelismo por tareas.
- src/main/scala/Benchmark/package.scala: funciones auxiliares para medicion de tiempos.
- src/test/scala/Pruebas.sc: pruebas generales existentes.
- src/test/scala/PruebasPersona3.sc: pruebas pequenas de 10 agentes para grafos e influencia.

Funciones principales de la Persona 3:
- showWeightedGraph: convierte una funcion de influencia especifica en una matriz.
- confBiasUpdate: actualiza las creencias usando sesgo de confirmacion.

Como compilar:
1. Abrir una terminal en la carpeta del proyecto.
2. Ejecutar: sbt compile

Pruebas recomendadas para Persona 3:
- Abrir src/test/scala/PruebasPersona3.sc en IntelliJ o Metals.
- Revisar showWeightedGraph(i1(10)), showWeightedGraph(i2(10)).
- Revisar confBiasUpdate(sbu10, i1(10)) y confBiasUpdate(sbm10, i1(10)).
