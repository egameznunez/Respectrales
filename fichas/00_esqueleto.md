# Ficha 00: esqueleto del paquete

**Rama:** `main` (es la única ficha que trabaja ahí, porque el repositorio está vacío).
**Modelo sugerido en Antigravity:** Neon.
**Objetivo:** un paquete vacío llamado `Respectrales` que se instale en Windows y pase `devtools::check()`.

## Qué crear

- `DESCRIPTION`
  - `Package: Respectrales` (con R mayúscula) y `Version: 0.0.0.9000`.
  - `Title: Índices Espectrales y Composiciones de Color con Sentinel-2 y Landsat`.
  - `Description:` dos o tres frases tomadas del resumen.
  - `Authors@R:` Emmanuel Jesus Gamez Nuñez, roles `aut` y `cre`. **Pide a Emmanuel su correo personal; no lo inventes ni uses uno institucional.** El ORCID se agregará después.
  - `License: GPL (>= 3)`, `Encoding: UTF-8`, `Language: es`, `Depends: R (>= 4.2.0)`.
  - `Imports: terra (>= 1.7-71)`. `Suggests: testthat (>= 3.0.0)` y `Config/testthat/edition: 3`.
- `LICENSE.md` con el texto de la GPL-3 (`usethis::use_gpl3_license()`).
- `R/Respectrales-package.R` con la ayuda general del paquete.
- `R/mensajes.R` con tres funciones internas: `informar()`, `avisar()` y `detener(problema, solucion)`, según la sección de mensajes de `CLAUDE.md`.
- `tests/testthat.R` y `tests/testthat/test-mensajes.R`.
- `README.md` en español: qué es, estado "en desarrollo", cómo se instalará y esta nota:
  > Basado en scripts originales del autor. La reestructuración como paquete se realizó con asistencia de inteligencia artificial; la metodología y la validación son del autor.
- `NEWS.md`.
- `.github/workflows/R-CMD-check.yaml`: corre el `check` en `windows-latest` y `ubuntu-latest` con cada pull request y cada cambio en `main`. Sin macOS.
- `CLAUDE.md`, `RESUMEN_Respectrales.md` y `fichas/`, copiados tal como se entregan.
- `referencia/`, con los scripts originales que ponga Emmanuel.
- `.gitignore`: `referencia/`, `*.tif`, `*.jp2`, `*.SAFE/`, `*.tar`, `*.tar.gz`, `*.zip`, `.Rproj.user`, `.Rhistory`, `.RData`. Con excepción para `tests/testthat/fixtures/`.
- `.Rbuildignore`: `CLAUDE.md`, `RESUMEN_Respectrales.md`, `fichas/`, `referencia/`, `.github/`, `LICENSE.md`.

## Qué no hacer

No crear todavía ninguna de las 12 funciones, ni versiones vacías de ellas.

## Está listo cuando

- [ ] `devtools::check()` da 0 errores y 0 advertencias. Las notas se explican.
- [ ] `devtools::install()` funciona en Windows, y después `library(Respectrales)` carga sin mensajes de error.
- [ ] `?Respectrales` abre la ayuda en español.
- [ ] `git status` no muestra nada de `referencia/`.
