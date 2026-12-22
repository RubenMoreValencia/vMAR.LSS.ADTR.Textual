# Correspondencia y límites H07

| R original | C23 |
|---|---|
| 02 extracción | Consumo de relaciones de vMAR.LSS.UDTMT |
| 03 puntos | Agrupación, rol, tipo, frecuencia, extremos y peso |
| 04 matriz | Clasificación de operador, fase, dirección e intensidad |
| 05 trayectoria | Orden por posición de origen y operador |
| 06 régimen | Conteos, prioridad de combinaciones y desempate por nombre |
| 07 métricas | Conteos e índices de trazabilidad, estabilización y transformación |
| 08 constructor | Unidad y lectura por reglas |
| vMAR.ADTR F7 | Archivo de eventos y verificación de bytes |
| vMAR.ADTR F8 | Red dirigida con evidencia indeterminada |

Repositorio auditado https://github.com/RubenMoreValencia/vMAR.ADTR/tree/de009e82e6e8f947df1d2f54fe590f587e407a2e

Contrato nativo utilizado: include/vmar_adtr/trajectory_archive.h, trajectory.h y relational_network.h. La API de texto utiliza etiquetas normalizadas de H04. No traslada directamente la dinámica de pérdida o gradiente F3 a texto. No se infiere causalidad a partir de orden, coincidencia de hashes o presencia de un operador.

La red usa nodos por posición y la tabla textual agrupa por forma normalizada. El tamaño de la red se limita por el contrato F8. El puente omite aristas con destino sintético, manteniéndolas en la matriz textual. La evidencia almacenada se refiere a bytes del operador, con polaridad indeterminada.

H06 fue aprobado con la observación de que la relación R «confirma --mejora--> proceso» convierte un sustantivo en operador. C conserva «evidencia --confirma--> mejora». Las reglas avanzadas de coordinación, rescate contextual, comparación y modificación de UDTMT permanecen pendientes de implementación posterior. Las comparaciones H07 sobre una misma matriz no validan esas reglas.

Las funciones R especializadas de presentación, interacción y preguntas de 11–19 se conservan como referencia. Su adaptación editorial e interactiva queda pendiente. La lectura científica central procede de 08. La validación R–C y macOS debe ejecutarse localmente.
