# ww-alert-shiny

Funciones en R para un dashboard de vigilancia en aguas residuales (Shiny) con datos de WastewaterSCAN. Por cada planta y patógeno:

- calculan la serie suavizada;
- calculan la probabilidad de crecimiento;
- aplican la regla de alerta del paper;
- dan un semáforo para el último dato.

Solo dependen de `data.table`; `ww_plot()` necesita además `plotly`.

## Flujo

```r
library(data.table)
for (f in list.files("R", full.names = TRUE)) source(f)
scan <- fread("https://storage.googleapis.com/wastewater-dev-data/scan.csv")[State_Abbr == "CA" & City %in% c("Sacramento", "Davis", "Merced")]
targets <- c("Influenza_A", "Influenza_B", "RSV", "SC2_N")

# 1. UNA VEZ (por ejemplo antes de cada temporada): calibrar el umbral y guardarlo
cal <- ww_calibrate(scan, targets, path = "thresholds.csv")

# 2. EN CADA ACTUALIZACIÓN: alertas con el umbral fijo de cada planta y patógeno
res <- ww_alert_all(scan, targets, calibration = read_calibration("thresholds.csv"))
res$summary                     # una fila por planta y patógeno: semáforo del último dato
ww_plot(res$results[[1]])       # figura de una serie (plotly)
```

## Funciones

| Archivo | Función | Qué hace |
|---|---|---|
| `ww_data.R` | `ww_long()` | Pasa el archivo de SCAN a formato largo: planta, patógeno, fecha, concentración, pozos de PCR. |
| | `ww_lod()` | LOD en tiempo real de cada muestra, solo con muestras **anteriores**. Con 6 pozos de PCR o más: la menor concentración cuantificada con ese mismo número de pozos (1000 copias/g hasta tener 5 positivos). Con menos de 6: el LOD de la última muestra con 6 o más, × (sus pozos / pozos actuales). Junta los patógenos de la planta (`by = "plant"`) o va por patógeno (`by = "target"`). |
| | `ww_prepare()` | Serie diaria de una planta y un patógeno. Un 0 es una observación censurada (< LOD); un día sin muestra es un faltante. |
| `ww_alert.R` | `ww_alert()` | Ajusta el modelo, calcula la probabilidad de crecimiento, aplica la alerta y el semáforo (detalle abajo). |
| | `ww_alert_all()` | Corre todas las plantas y patógenos. Toma el umbral de la calibración. Si una serie falla, devuelve "datos insuficientes" y sigue con las demás. |
| | `ww_threshold_for()` | Umbral de una planta y patógeno: el propio de la planta, si no el del patógeno, si no 62%. |
| `ww_calibrate.R` | `ww_calibrate()` | Elige el umbral de cada patógeno y planta (detalle abajo). |
| | `read_calibration()` | Lee la tabla guardada. |
| `ww_plot.R` | `ww_plot()` | Figura plotly en dos paneles (detalle abajo). |
| `ww_core.R` | internas (`.ww_*`) | Filtro de Kalman con censura, suavizado RTS, ajuste, probabilidad de crecimiento, regla. Copiadas del repositorio del paper. |

## Qué devuelve `ww_alert()`

Una lista con cinco partes:

- **`daily`**, una fila por día:
  - nivel suavizado con IC 95% (log10);
  - nivel y pendiente filtrados;
  - tiempo de duplicación;
  - `P_growth`, la probabilidad de subir al menos el umbral en 14 días;
  - `P_up`, la probabilidad de subir algo;
  - `change_pct`, `change_lo`, `change_hi`: el cambio en los últimos 14 días que estima el modelo, en %, con su IC 80% (filtrado, tiempo real). Es la versión del modelo del cambio porcentual de dos semanas. Queda en `NA` (con `change_below_lod = TRUE`) si el nivel de hoy o el de hace 14 días está bajo el LOD, porque ahí el nivel censurado está sesgado hacia abajo y el cambio saldría exagerado;
  - `alert`;
  - `status`, `label` y `colour` del semáforo;
  - `below_lod`, si el nivel está bajo el LOD.
- **`episodes`**: inicio y fin de cada ventana de alerta.
- **`current`**: el estado del último dato, que es lo que va en el dashboard. Incluye el cambio en 14 días con su intervalo (`change_pct`, `change_lo`, `change_hi`).
- **`diagnostics`**: número de muestras, % censurado, parámetros, convergencia y avisos.
- **`settings`**: umbral, regla y si la combinación es la que se evaluó en el paper (`validated`).

## Figura de `ww_plot()`

- **Arriba:**
  - los datos; los no detectados se dibujan como triángulos en el LOD;
  - el nivel suavizado con su banda; bajo el LOD se dibuja punteado en el LOD (ver nota 3);
  - en rojo, las ventanas de alerta.
- **Abajo:** P(crecimiento) con el umbral de la regla, y el último punto con el color del semáforo. Al pasar el cursor se ve también el cambio en 14 días con su intervalo.

## Calibración que hace `ww_calibrate()`

Aquí se describen los valores por defecto de la función. **El dashboard usa otros** (ver "Cambio local (2026-12-08)" al final).

Elige, entre 25, 30, 40, 50 y 62% en 14 días, el umbral **más alto** que todavía detecta al menos el 90% de las ondas pasadas.

- **Ondas pasadas:** máximos del nivel suavizado al menos 0.3 log10 sobre el valle previo, con el pico sobre el LOD.
- **Onda detectada:** una alerta empieza entre 30 días antes del valle y el pico.
- **Si ningún umbral llega al 90%:** el más alto que alcanza la mejor detección posible.
- **Por patógeno:** se calibra juntando todas las plantas.
- **Por planta:** una planta tiene umbral propio solo si tiene al menos 5 ondas; si no, hereda el del patógeno.

La tabla trae, para cada fila:
- ondas;
- % detectadas;
- alertas fuera de onda por año;
- anticipación media al pico;
- si se cumplió el criterio (`criterion_met`).

## Semáforo (último dato)

| Estado | Condición |
|---|---|
| Alert (rojo) | Se cumple la regla: 14 días contados con P ≥ 0.5 (con pausas, ver abajo), P ≥ 0.5 el día de inicio y 3 de las últimas 5 muestras cuantificadas (`min_quantified`). |
| Possible rise (naranja) | P ≥ 0.5 hoy, pero aún no se cumplen los 14 días contados o el requisito de cuantificación. |
| No rise (verde) | P < 0.5. |
| Insufficient data (gris) | Menos de 61 días de datos, último dato hace más de 14 días, o menos de 3 positivos. |

Los textos y colores se cambian con el argumento `status_labels` (por ejemplo, para ponerlos en español).

## Notas

1. **Tiempo real.** Cada actualización ajusta el modelo una vez con toda la serie hasta hoy. Para el **último día** eso es tiempo real estricto: parámetros y filtro usan solo datos hasta ese día. Las ventanas históricas usan los parámetros de hoy, así que son retrospectivas. En el paper, con su propia regla (sin pausa, sin reinicio tras huecos y con un LOD por planta y patógeno), dieron casi las mismas alertas que re-estimando en tiempo real: el mismo día de inicio en 62% de las temporadas y a menos de 7 días en 86%. Esa concordancia no se ha medido para la regla de este dashboard.
2. **Filtrado y suavizado.** La alerta y la probabilidad salen del estado **filtrado** (datos hasta cada día). La curva que se dibuja es la **suavizada** (usa datos posteriores).
3. **Nivel bajo el LOD.** Con censura, el nivel bajo el LOD está sesgado hacia abajo. Por eso la figura no muestra ese valor.
4. **Validación.** Solo influenza A y RSV, con 62%, la regla conservadora, sin pausa (`n_pause = 0`) y sin reinicio tras huecos (`gap_days = Inf`), se evaluaron en el paper (y aun así los parámetros y el LOD del dashboard no son los del paper). Para otras combinaciones, `current$validated` es `FALSE` y `diagnostics$note` lo dice. La calibración describe el compromiso en la historia de cada serie, pero no valida las alertas: las ondas de referencia salen del mismo modelo.
5. **Recalibración.** Calibrar una vez y dejar el umbral fijo. Si se recalibra en cada actualización, cambian también las alertas pasadas.

---

> **Cambio local (2026-12-02):** `ww_plot()` recibe un argumento opcional `labels` (lista de textos) para traducir la figura, y la figura añade a la leyenda la entrada de las ventanas de alerta (franja roja). Sin `labels`, los textos son los originales en inglés. Las demás funciones no se modificaron.
>
> **Cambio local en `ww_calibrate()` (2026-12-02):** se agregaron tres argumentos opcionales, sin ellos la función se comporta como la original.
> - `half_life` (años): pondera cada onda y cada día por antigüedad (`0.5^(edad/half_life)`); ondas, detecciones, alertas fuera de onda y años de datos se cuentan con esos pesos.
> - `groups` (lista nombrada de patógenos) y `min_waves_target`: un patógeno hereda el umbral de su grupo, calculado con las ondas sumadas del grupo. Un nivel (planta, patógeno, grupo) usa su propio umbral solo si tiene al menos `min_waves_*` ondas efectivas y detecta al menos una; si no, hereda del nivel superior. Si el grupo tampoco sirve, usa la mediana de los patógenos calibrados que cumplieron el criterio de detección (ajustada a la malla; `default_threshold` solo si no hay ninguno).
> - Los grupos, la vida media, la malla y la regla de estabilidad (mediana entre vidas medias 1, 2 y 3 años cuando difieren más de 10 puntos) se definen en `R/ww_alerts.R` (`ww_calibrate_dashboard()`), no aquí.
>
> **Cambio local (2026-12-02): `min_quantified` por patógeno.** `ww_alert_all()` y `ww_calibrate()` reciben `min_quantified_by` (vector nombrado patógeno → mínimo de muestras cuantificadas entre las últimas 5), que sustituye a `min_quantified` solo para esos patógenos. Sin el argumento, el comportamiento es el original. El dashboard lo define en `config$ww_alerts$min_quantified_by_target` (`R/01_config.R`): HMPV_4 usa 2; el resto, 3.
>
> **Cambio local (2026-12-03): pausa en la regla de alerta.** En `.ww_rule()` (`ww_core.R`), un día con P < 0.5 pero con `P_up` > 0.5 (lo más probable sigue siendo que la serie sube) no suma ni reinicia el conteo, hasta `n_pause = 3` días seguidos; así un no detectado cerca del LOD no reinicia una subida. El conteo se reinicia si `P_up` ≤ 0.5 o la pausa pasa de 3 días. La alerta empieza en un día con P ≥ 0.5 y 14 días contados; el final no cambia. `n_pause = 0` es la regla original. La usan las alertas y `ww_calibrate()`, y aplica a las reglas `conservative` y `early`. **La regla con pausa no es la evaluada en el paper**; `current$validated` es `FALSE` mientras `n_pause` sea mayor que 0. `ww_alert()` recibe `n_pause` (por defecto 3). En las 4 plantas del dashboard, con toda la historia y los umbrales del 2026-12-08, las alertas pasan de 189 (sin pausa) a 199, y los inicios en junio–agosto de 24 a 25.
>
> **Cambio local (2026-12-08): criterios de calibración del dashboard.** `ww_calibrate()` recibe `min_real_waves_plant` (olas sin ponderar que necesita una planta para tener umbral propio; 0 = comportamiento original). `ww_calibrate_dashboard()` (`R/ww_alerts.R`) usa: olas de al menos 0.4 log10, unas 2.5 veces el valle (`min_rise`; el original usa 0.3), umbrales candidatos de 20 a 75 %, y umbral propio por planta con al menos 3 olas reales y 1 efectiva; si no, el del patógeno. Esto sustituye lo que dicen las notas anteriores sobre la malla y los umbrales por planta.
>
> **Cambio local (2026-12-08): LOD según el número de pozos.** `ww_lod()` ya no separa las muestras en dos grupos (8 pozos o más / menos de 8). Desde 6 pozos (`WW_WELLS_REF`) usa el número exacto; con menos hay muy pocos positivos para estimarlo, así que escala el LOD de la última muestra anterior con 6 o más por (sus pozos / pozos actuales). El escalado supone que el LOD es inversamente proporcional al número de pozos: es una **aproximación**, no el LOD del laboratorio. Si falta el número de pozos, se toma el de la muestra anterior de esa planta y patógeno. La columna `wells_group` pasa a ser `wells_used`. `by = "target"` ya no reproduce exactamente el LOD del paper. Al recalibrar con esta regla no cambió ningún umbral.
>
> **Sincronizado con el original (2026-12-02):** `ww_alert.R` y `ww_core.R` se reemplazaron por las versiones de `ww-alert-shiny/R/`, que exponen el cambio en 14 días (`change_pct`, `change_lo`, `change_hi`, `change_below_lod`; `.ww_growth()` devuelve `d_mean` y `d_sd`). `ww_plot.R` conserva el cambio local de `labels` y muestra el cambio en el tooltip, también traducible.
>
> **Nota de integración:** copia local hecha el 2026-12-02 desde `Pranav/When Does Epidemic Growth Matter/ww-alert-shiny/`. `thresholds.csv` NO se copió (calibrado con otras plantas). A partir de esta fecha se usa solo esta copia.
