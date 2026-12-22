# vMAR.LSS.ADTR.Textual · LSS-H07

Candidato 0.1.0-h07 en C23. Clasifica transformaciones lingüísticas, construye puntos referenciales, trayectoria, régimen, métricas y lectura. Adapta las observaciones y relaciones de H06 a contratos públicos de vMAR.ADTR.

## Dependencias

Mantenga vMAR.LSS, vMAR.LSS.ES, vMAR.LSS.Lexico, vMAR.LSS.PLN y vMAR.LSS.UDTMT como directorios hermanos. La dependencia ADTR procede del repositorio oficial https://github.com/RubenMoreValencia/vMAR.ADTR

La revisión auditada es de009e82e6e8f947df1d2f54fe590f587e407a2e. VERSION de distribución 1.0.0, núcleo C23 0.3.0. La construcción usa el repositorio local hermano vMAR.ADTR o un paquete instalado mediante find_package(vmar_adtr 0.3 CONFIG REQUIRED). No se distribuye una copia de ADTR dentro de este proyecto.

Si ya tiene el repositorio, compruebe su revisión y estado con git -C ../vMAR.ADTR rev-parse HEAD y git -C ../vMAR.ADTR status --short. Para una copia nueva desde el directorio del proyecto, puede usar los comandos siguientes. Si el directorio ya existe, revise su estado antes de cambiar su revisión.

~~~sh
git clone https://github.com/RubenMoreValencia/vMAR.ADTR.git ../vMAR.ADTR
git -C ../vMAR.ADTR checkout --detach de009e82e6e8f947df1d2f54fe590f587e407a2e
~~~

CMake admite VMAR_ADTR_SOURCE_DIR para otra ruta. Si HEAD difiere de la revisión auditada, emite una advertencia. La revisión efectiva debe registrarse antes de aprobar.

## Lion C / CLion

Desde vMAR.LSS.ADTR.Textual

~~~sh
cmake -S . -B build-h07 -DCMAKE_BUILD_TYPE=Debug -DCMAKE_C_COMPILER=clang
cmake --build build-h07 --parallel
ctest --test-dir build-h07 --output-on-failure
./build-h07/lss_atx_cli ../vMAR.LSS.ES/resources/es "La evidencia confirma la mejora del proceso." "¿Qué cambia en el texto?"
./build-h07/lss_atx_cli ../vMAR.LSS.ES/resources/es "La evidencia confirma la mejora del proceso." "¿Qué cambia en el texto?" --matrix
./build-h07/lss_atx_cli ../vMAR.LSS.ES/resources/es "La evidencia confirma la mejora del proceso." "¿Qué cambia en el texto?" --points
~~~

## RStudio

~~~r
setwd("/Users/rubenmorevalencia/Desktop/vMAR_LSS_Proyecto/vMAR.LSS.ADTR.Textual")
source("scripts/validar_H07.R", encoding = "UTF-8")
~~~

El oráculo compara clasificación, puntos, métricas, régimen y lectura sobre las mismas relaciones emitidas por C. Evalúa la capa ADTR textual, manteniendo separada la equivalencia del extractor UDTMT.

## Uso científico

Las transformaciones se clasifican mediante reglas del R original. Los puntos se agrupan por forma normalizada, conservando frecuencia y posiciones. El puente crea eventos por token y relaciones dirigidas en la red ADTR. Los hashes comprueban igualdad de bytes del texto aportado. Las relaciones se registran con evidencia semántica indeterminada y no reciben apoyo automático.

La identidad nativa es documental y posicional. El orden textual no constituye precedencia causal. Las relaciones con destino sintético se mantienen en la matriz textual y se omiten de la red nativa. Se admiten hasta 256 tokens por unidad. Dividir documentos mayores requiere una política explícita de segmentación.

La unidad ADTR textual toma prestada UDTMT. Libere primero lss_atx_free y después UDTMT y PLN. Los punteros devueltos por los accesores son vistas válidas mientras exista la unidad.

## Estado

Candidato para validación local. Consulte docs/CONTRATOS.md para límites y trabajo pendiente. La publicación del repositorio queda a cargo del propietario.
