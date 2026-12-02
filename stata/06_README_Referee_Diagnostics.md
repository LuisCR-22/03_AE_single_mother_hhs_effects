# 06_Referee_Diagnostics.do — cómo correrlo

Diagnósticos pedidos por los referees de JDE (DEVEC-D-26-00767) y resultados de respaldo para la charla del congreso RIB. **No cambia la especificación base del paper**: la replica y añade pruebas alrededor de ella. Fue escrito sin acceso a los datos, así que no se ha corrido todavía; cada sección está envuelta en `capture noisily`, de modo que si una falla las demás siguen.

## Pasos

1. Abrir Stata 16 o superior. Si faltan paquetes, el archivo se detiene y muestra cómo instalarlos (`rdrobust`, `rddensity`, `lpdensity`).
2. Revisar el bloque `0. PATHS AND SETTINGS`: usa la misma `project_dir` y el mismo `.dta` que `02_Reestimation_RD_Asiste.do`.
3. Correr `do 06_Referee_Diagnostics.do` (tarda varios minutos: unas 200 estimaciones de `rdrobust`).
4. En el log, buscar:
   - `REPLICATION CHECK`: la fila `A_sons_base` o `A_sons_base_noedu` debe dar 0.160. Si es la segunda, cambiar `global covs_base` a `"miembros urbano prop_male"` y volver a correr.
   - `Households: ... | regions: N | states: M`: confirma cuántos clústeres hay (se espera 5 regiones y 27 estados).
   - Líneas `ERROR`.
5. Subir a Overleaf, carpeta `Paper/Images/`:
   - `Outputs/03_Referee_Diagnostics/06_rerun_macros.tex`
   - `Outputs/03_Referee_Diagnostics/Images/06_RD_sons_robustness.png`
   - `Outputs/03_Referee_Diagnostics/Images/06_RD_quarter_gender.png`
   Las diapositivas de respaldo "RD design", "Inference", "Gender", "Transfer cut", "Eligibility rule" y "Pre-program" aparecen solas cuando existe `06_rerun_macros.tex`.
6. Compartir `06_diag_results.xlsx` y el log para actualizar el paper y la carta de respuesta.

## Qué responde cada sección

| Sección | Pregunta del referee | Salida |
|---|---|---|
| A | Diseño RD transparente (R2.3, editor iii) | ancho de banda, N efectivo por lado, puntos de soporte, hogares exactamente en R$522,50, número de clústeres |
| B | Clúster con 5 regiones (R2.5) | errores con 27 estados y HC1, mismo ancho de banda |
| C | Masa en el corte, heaping, densidad (R2.4) | corte codificado como elegible, donut 1/5/10/20, densidad a nivel hogar |
| D | Una sola especificación central (R1.9) | sin covariables, msetwo, p=2 (apéndice) a nivel hogar |
| E | Balance local y descriptivos de la muestra RD (R1.5, R2) | prueba conjunta, hojas `rd_sample_*` |
| F | Suavidad antes del programa (R1.8) y variable de asignación pre-tratamiento (R2.4) | 2019 en R$499; asistencia 2019 de los hogares 2020 en el corte 2020; asistencia 2020 contra ingreso 2019 (corte R$499) |
| G | Prueba formal de género (R2.6) | RD agrupado con interacción hija, Wald, a nivel hogar y persona |
| H | Reducción de la transferencia (R1.3) | efectos por trimestre; Q4 (R$600) vs Q2–Q3 (R$1.200) |
| I | Regla legal "per cápita ≤ ½ SM **o** total ≤ 3 SM" | RD por tamaño del hogar; RD en ingreso total R$3.135 |

## Convención de signos

Todo número guardado es **efecto de la elegibilidad** (elegible menos no elegible).
