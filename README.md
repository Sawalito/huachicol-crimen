# ¿Qué pasa cuando el Estado le cierra un negocio al crimen?

Código y datos para reproducir el informe *El plan contra el robo de combustible de 2018 y los delitos en los municipios con ductos de Pemex* (Inferencia Causal, ITAM). Cada cifra, cuadro y figura del informe se genera con estos scripts a partir de datos públicos.

- **Informe:** [`informe/informe.pdf`](informe/informe.pdf). El cuerpo y las referencias ocupan 8 páginas; después viene el apéndice.
- **Pregunta:** ¿cuál fue el efecto del plan contra el robo de combustible de diciembre de 2018 sobre la extorsión, el robo a transportista, el secuestro, el narcomenudeo y el homicidio doloso en los municipios con ductos de refinados de Pemex, entre 2015 y 2025?
- **Diseño:** diferencias en diferencias con una sola fecha de tratamiento y event study trimestral, con la metodología de Battiston, Daniele, Le Moglie y Pinotti (2024, *The Economic Journal* 134: 2685–2711). Tratados: 259 municipios con ducto. Control principal: 347 vecinos sin ducto. Control alternativo: 1,772 no vecinos.

## Cómo correrlo

Requisitos:
- R con los paquetes `data.table`, `fixest`, `arrow`, `readxl` y `digest`. Se probó con R 4.6.1 y `fixest` 0.14.2 (ver abajo). Con versiones anteriores de `fixest`, la sintaxis de `ssc()` puede ser distinta.
- Para compilar el PDF, una distribución de LaTeX con `pdflatex` (TeX Live o MiKTeX).
- Unos 2 GB libres en disco y al menos 6 GB de RAM (el pico medido fue de 3.5 GB).
- Conexión a internet, para bajar los datos la primera vez (unos 870 MB).

```r
install.packages(c("data.table", "fixest", "arrow", "readxl", "digest"))
```

Desde la raíz del repositorio:

```bash
Rscript codigo/00_correr_todo.R
```

El script hace todo en orden y tarda unos 2 minutos en una laptop, más el tiempo de descarga:

1. Baja los datos crudos y verifica que la huella SHA-256 de cada archivo sea la registrada.
2. Corre las estimaciones.
3. Escribe todas las cifras del informe en `informe/cifras.tex`.
4. Genera los cuadros y las figuras.
5. Compila `informe/informe.pdf`.
6. Compara cada cifra (texto exacto) y cada archivo de resultados (tolerancia 1e-8) contra los que vienen en el repositorio, e imprime cuántos coinciden.

En una corrida desde cero, en un clon nuevo de este repositorio, salieron 87 de 87 cifras y 26 de 26 archivos de resultados idénticos. El texto del PDF también fue idéntico; el archivo PDF solo cambia en su fecha interna de compilación.

También se pueden correr los scripts uno por uno, siempre desde la raíz y en el orden de la tabla de abajo.

## Datos

Todos los datos son públicos. `datos/fuentes.csv` lista, para cada archivo crudo:
- una descripción;
- la página oficial desde la que se descarga, que se puede abrir en el navegador;
- la URL directa del archivo, que usa el script;
- la URL de la copia de respaldo en el release, cuando la hay;
- el tamaño en bytes;
- la huella SHA-256;
- la fecha de descarga;
- la licencia.

| Archivo en `datos/crudos/` | Fuente | Para qué se usa |
|---|---|---|
| `zenodo/3-replication-package.zip` | Paquete de replicación de Battiston et al. (2024), [Zenodo 11236210](https://zenodo.org/records/11236210), CC BY 4.0. md5 publicado `80401e14b5abee34380ff69dd88cc1b1` | Ductos, Terminales de Almacenamiento y Reparto (TAR), vecinos, ductos de gas y presencia de cárteles 2000–2010 (caso original) |
| `sesnsp/IDM_NM_dic25.csv` | SESNSP, incidencia delictiva municipal del fuero común, [datos.gob.mx](https://www.datos.gob.mx/dataset/incidencia_delictiva), CC BY 4.0 | Los cinco delitos y los resultados secundarios, 2015–2025 |
| `inegi/edr_AAAA_csv.zip` (2015–2025) | INEGI, [Estadísticas de Defunciones Registradas](https://www.inegi.org.mx/programas/edr/), datos abiertos, Términos de Libre Uso | Homicidios de validación |
| `conapo/00_Republica_mexicana.zip` | SGCONAPO, [Reconstrucción y proyecciones de la población de los municipios de México 1990–2040](https://www.gob.mx/conapo/documentos/reconstruccion-y-proyecciones-de-la-poblacion-de-los-municipios-de-mexico-1990-2040), botón "Nacional"; publicación oficial, sin licencia explícita | Población (denominador de las tasas) |

**Si una descarga falla.** El servidor del SESNSP (`repodatos.atdt.gob.mx`) rechaza a veces las descargas automáticas, y el INEGI llega a reemplazar sus archivos. Por eso los 14 archivos crudos también están publicados, idénticos (misma SHA-256), como assets del release [`datos-v1`](https://github.com/Sawalito/huachicol-crimen/releases/tag/datos-v1) de este repositorio. La fuente primaria sigue siendo la página oficial de cada uno.

**Versión con datos.** También se entrega un zip que ya trae los datos crudos en `datos/crudos/`, divididos por fuente (`conapo/`, `inegi/`, `sesnsp/`, `zenodo/`). Con esa versión, `01_descarga_datos.R` solo verifica las huellas y no baja nada.

`01_descarga_datos.R` sigue este orden:
1. Si el archivo ya está en `datos/crudos/` y su huella coincide, no lo vuelve a bajar.
2. Intenta la URL oficial.
3. Si la URL oficial falla o el archivo no tiene la huella esperada, usa la copia del release.
4. Si nada coincide, se detiene e indica la página oficial desde la que se baja a mano y en qué carpeta guardarlo.

**Insumos capturados a mano** (`datos/manuales/`), cada fila con su fuente:
- `crosswalk_municipios.csv`: municipios creados después de 2010 y su municipio de origen, según la [nota del INEGI sobre los municipios nuevos del Censo 2020](https://www.inegi.org.mx/contenidos/programas/ccpv/2020/doc/Censo2020_CPV_nuevos_municipios_a.pdf).
- `mapeo_resultados.csv`: el subtipo del SESNSP que corresponde a cada delito y la definición del homicidio del INEGI.
- `calendario_plan.csv`: el anuncio y el inicio del plan, y la compra de 671 pipas, con dos fuentes por hecho:
  - el inicio del plan: la versión estenográfica de la conferencia presidencial del 27 de diciembre de 2018 y [BBVA Research, DT 19/09](https://www.bbvaresearch.com/wp-content/uploads/2019/07/Crisis_escasez_de_gasolina_WP1909.pdf), p. 3;
  - las pipas: [SHCP, Comunicado 008-2019](https://www.gob.mx/cms/uploads/attachment/file/431424/Comunicado_SHCP_008_2019.pdf) y *El Financiero* (24 de enero de 2019).
  Las URL de todas las fuentes están en el archivo.

## Scripts

| Script | Qué hace | Salidas |
|---|---|---|
| `codigo/comun.R` | Funciones comunes: rutas, corrección de muestra pequeña equivalente a `reghdfe`, prueba conjunta de los previos y event study | — |
| `codigo/01_descarga_datos.R` | Descarga, verificación SHA-256 y extracción de `final.csv` y de la población de CONAPO | `datos/crudos/`, `datos/intermedios/` |
| `codigo/replicacion/10_tabla2_did.R` | Caso original: Tabla 2 del paper, comparada con lo publicado | `resultados/replicacion/tabla2_comparacion.csv` |
| `codigo/replicacion/11_figura5_event_study.R` | Caso original: Figura 5 y prueba conjunta de 2000–2005 | `fig5_*.csv` |
| `codigo/replicacion/12_placebo_gas.R` | Caso original: placebo con ductos de gas | `placebo_gas_comparacion.csv` |
| `codigo/extension/20_tratamiento.R` | Tratados, vecinos y no vecinos con la clasificación del paper | `datos/intermedios/tratamiento_extension.csv` |
| `codigo/extension/21_homicidios_inegi.R` | Homicidios del INEGI por municipio y mes de ocurrencia | `inegi_*.csv` (incluye el registro tardío), panel de homicidios |
| `codigo/extension/22_panel.R` | Panel municipio-mes 2015–2025 (SESNSP + CONAPO + INEGI) | `datos/intermedios/panel_resultados_mun_mes.parquet`, `sesnsp_*.csv`, `balance_previo_anual_mun.csv`, `conapo_geografia.csv` |
| `codigo/extension/23_did_event_study.R` | DiD principal con vecinos, robusteces, placebos y event study | `tamanos_muestra.csv`, `did_resultados.csv`, `event_study_vecinos.csv`, `prueba_previos_vecinos.csv` |
| `codigo/extension/24_event_study_no_vecinos.R` | Event study con no vecinos | `event_study_no_vecinos.csv`, `prueba_previos_no_vecinos.csv` |
| `codigo/extension/25_progresivas_descriptivos.R` | Descriptivos previos, cruces de bases y especificaciones progresivas | `descriptivos_previos.csv`, `emparejamiento.csv`, `progresivas.csv` |
| `codigo/extension/26_desbordamiento.R` | Desbordamiento: vecinos contra no vecinos (DiD, event study y balance) | `desbordamiento_*.csv` |
| `codigo/extension/27_desbordamiento_tercil.R` | Desbordamiento con efectos fijos de tercil de población × mes | `desbordamiento_tercil_did.csv` |
| `codigo/informe/30_cifras_tablas_figuras.R` | Escribe cada cifra del informe, los cuadros y las figuras (ver nota abajo) | `informe/cifras.tex`, `informe/tablas/`, `informe/fig/` |

Sobre `30_cifras_tablas_figuras.R`:
- Escribe cada cifra del informe como una macro de LaTeX: ningún resultado está tecleado. Solo se escriben a mano los datos citados del paper, los umbrales y las fechas del diseño.
- Verifica con `stopifnot` las afirmaciones cuantitativas del texto: signos, significancia, conteos y comparaciones (por ejemplo, "ningún delito es significativo al 5 %").

## Estructura

```
codigo/        scripts (ver tabla)
datos/         fuentes.csv, manuales/; crudos/ e intermedios/ se llenan al correr (no se versionan)
resultados/    salidas de las estimaciones (CSV), versionadas para poder compararlas
informe/       informe.tex, citas_paper.tex, cifras.tex, tablas/, fig/ e informe.pdf
```

## Entorno en el que se generaron los resultados

R 4.6.1 con `data.table` 1.18.6.1, `fixest` 0.14.2, `arrow` 26.0.1, `readxl` 1.5.0 y `digest` 0.6.39; pdfTeX de TeX Live 2026; Linux. La semilla es `20261122`, aunque ninguna estimación es aleatoria.

## Cita

Si usas este código, cita también el paper original y su paquete de replicación:

Battiston, G., Daniele, G., Le Moglie, M. y Pinotti, P. (2024). Fuelling Organised Crime: The Mexican War on Drugs and Oil Theft. *The Economic Journal*, 134, 2685–2711. https://doi.org/10.1093/ej/ueae047
