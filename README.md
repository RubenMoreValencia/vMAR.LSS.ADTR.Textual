> **Continuidad H21** · Consulta [el expediente de cierre](docs/CIERRE_H21.md). H20 aprobado por el investigador. H21 pendiente de aceptación local.

# vMAR.LSS.ADTR.Textual

[Español](README.md) · [English](README.en.md)

## Función

Adapta unidades a transformaciones y regímenes.

## Flujo

```mermaid
flowchart TD
  n0["UDTMT"]
  n1["adaptación ADTR"]
  n2["métricas"]
  n0 --> n1 --> n2
```

## Dependencias

- [vMAR.LSS.UDTMT](https://github.com/RubenMoreValencia/vMAR.LSS.UDTMT)
- [vMAR.ADTR](https://github.com/RubenMoreValencia/vMAR.ADTR)

Ubica los repositorios LSS como carpetas hermanas con los nombres indicados. Se requieren las dependencias transitivas. Las revisiones externas se fijan en los contratos y archivos lock existentes. Registra los commits LSS después de publicar.

## Python

Requiere Python 3.10+, CMake 3.21+ y un compilador C23. La interfaz ejecuta el motor C sin paquetes Python adicionales. Ejecuta desde la raíz del proyecto.

```bash
python3 python/vmar_lss_adtr_textual.py build --adtr /absolute/path/to/vMAR.ADTR
python3 python/vmar_lss_adtr_textual.py run -- "../vMAR.LSS.ES/resources/es" 'La evidencia confirma la mejora.' '¿Qué evidencia hay?'
```

```python
from vmar_lss_adtr_textual import analyze
result = analyze('../vMAR.LSS.ES/resources/es', 'La evidencia confirma la mejora.', '¿Qué evidencia hay?')
```

Desde la raíz, ejecuta los ejemplos con PYTHONPATH=python para habilitar las importaciones.

## Validación y publicación

Consulta RELEASE_ID.json para el estado histórico y docs/VALIDACION_PUBLICACION.md para las comprobaciones actuales. Conserva los contratos y referencias R. Publica el contenido de esta carpeta como raíz del repositorio. Los commits y la publicación corresponden al propietario.

## H15 candidato

La proyección opcional de alcance coordina PLN con transformaciones ADTR.Textual. Consulte [alcance H15](docs/ALCANCE_H15.md).
