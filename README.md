# Catastro de asociatividad FACSO

Informe reproducible sobre el catastro de núcleos y programas, para la reformulación de la política de asociatividad.

## Estructura

- `input/catastro.xlsx`: respuestas del formulario (hoja 1) y registro de iniciativas (hoja 2).
- `R/funciones.R`: carga, limpieza, cruce con el registro y codificación de respuestas abiertas. Los datos de contacto se descartan al cargar.
- `informe.qmd`: el informe. Todas las cifras del texto se calculan en línea a partir del Excel.

## Generar el informe

Requiere R (≥ 4.3) con `readxl`, `dplyr`, `tidyr`, `stringr`, `purrr`, `ggplot2` y `knitr`, y Quarto.

```bash
quarto render informe.qmd            # HTML y Word
quarto render informe.qmd --to html  # solo HTML
```

Si Quarto no encuentra R, indique su ruta antes de renderizar, por ejemplo:

```bash
export QUARTO_R="C:/Program Files/R/R-4.5.1/bin"
```

## Al actualizar los datos

- Si el formulario cambia de orden o de preguntas, ajuste las posiciones de columna en `leer_respuestas()`.
- Los temas de las respuestas abiertas se asignan con el diccionario `temas_abiertas` de `R/funciones.R` (expresiones regulares editables; una respuesta puede tener varios temas).
- Los textos interpretativos del informe están redactados para los datos actuales: revíselos si los números cambian mucho.
