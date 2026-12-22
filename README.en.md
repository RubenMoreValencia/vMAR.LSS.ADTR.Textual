# vMAR.LSS.ADTR.Textual

[Español](README.md) · [English](README.en.md)

## Purpose

Adapts units to transformations and regimes.

## Flow

```mermaid
flowchart TD
  n0["UDTMT"]
  n1["ADTR adaptation"]
  n2["metrics"]
  n0 --> n1 --> n2
```

## Dependencies

- [vMAR.LSS.UDTMT](https://github.com/RubenMoreValencia/vMAR.LSS.UDTMT)
- [vMAR.ADTR](https://github.com/RubenMoreValencia/vMAR.ADTR)

Place LSS repositories in sibling directories with the names shown. Transitive dependencies are required. External revisions are pinned in the existing contracts and lock files. Record LSS commits after publication.

## Python

Requires Python 3.10+, CMake 3.21+ and a C23 compiler. The interface runs the C engine without additional Python packages. Run from the project root.

```bash
python3 python/vmar_lss_adtr_textual.py build --adtr /absolute/path/to/vMAR.ADTR
python3 python/vmar_lss_adtr_textual.py run -- "../vMAR.LSS.ES/resources/es" 'La evidencia confirma la mejora.' '¿Qué evidencia hay?'
```

```python
from vmar_lss_adtr_textual import analyze
result = analyze('../vMAR.LSS.ES/resources/es', 'La evidencia confirma la mejora.', '¿Qué evidencia hay?')
```

From the project root, run examples with PYTHONPATH=python to enable imports.

## Validation and publication

See RELEASE_ID.json for historical status and docs/VALIDACION_PUBLICACION.md for current checks. Preserve contracts and R references. Publish this directory as the repository root. The owner manages commits and publication.
