# Fußglättung Prototyp – Vorher/Nachher (Salsaventura-Stichprobe)

Stand: 27.12.2026, nachts. Nichts committet, Live-Katalog `web/public/mocap/training_prompthmr/salsaventura/` unverändert.

Schalter: `convert_prompthmr_to_salsa_glb.py --foot-smooth` (Standard: aus). Ohne Schalter bzw. mit `--no-foot-smooth` ist die Ausgabe byte-identisch mit dem bisherigen Konverter (geprüft an Clip 17).

Vergleichsordner: `/Volumes/ORICO/rgb-mocap-prototype/prompthmr_convert/foot_smooth_compare/`

- `before/<stem>/` und `after/<stem>/`: SMPL-X-GLB + bekleidete GLB mit Dance Heels (unkomprimiert)
- `meshopt/before/` und `meshopt/after/`: Meshopt-komprimierte bekleidete GLBs
- `metrics.json` (bekleidet + Heels), `metrics_raw_smplx.json` (direkt nach dem Konverter)
- `variants/`: Tuning-Versuche (nolock, nosmooth, ikonly) für Clip 01 und 31

Standphasen werden immer aus der Vorher-Bewegung bestimmt und für beide Versionen gleich verwendet.

## A. Direkt nach dem Konverter (SMPL-X-Körper, vor Kleidung und Heels)

| Clip | Rolle | Stand-Sohle über Boden Mittel cm (vor → nach) | p95 cm | Eindringen Mittel cm | Eindringen max cm | Stand-Rutschen cm/s |
|---|---|---|---|---|---|---|
| 01 | Leader | 1.52 → 0.19 | 2.5 → 0.96 | 0.2 → 0.0 | 0.33 → 0.0 | 8.45 → 6.38 |
| 01 | Follower | 1.85 → 0.17 | 2.78 → 0.8 | 0.0 → 0.0 | 0.0 → 0.0 | 17.01 → 15.33 |
| 06 | Leader | 2.28 → 0.2 | 3.45 → 1.11 | 0.37 → 0.0 | 0.66 → 0.0 | 15.41 → 13.15 |
| 06 | Follower | 0.25 → 0.01 | 1.28 → 0.0 | 0.5 → 0.0 | 1.07 → 0.0 | 5.44 → 2.63 |
| 17 | Leader | 1.59 → 0.21 | 2.73 → 1.01 | 0.66 → 0.0 | 1.48 → 0.01 | 21.01 → 20.17 |
| 17 | Follower | 1.1 → 0.1 | 2.23 → 0.7 | 0.34 → 0.0 | 1.0 → 0.0 | 18.01 → 14.88 |
| 23 | Leader | 1.98 → 0.24 | 2.85 → 1.49 | 0.24 → 0.0 | 0.29 → 0.0 | 19.99 → 19.12 |
| 23 | Follower | 1.23 → 0.21 | 2.09 → 1.66 | 0.92 → 0.0 | 3.6 → 0.0 | 20.58 → 18.32 |
| 31 | Leader | 1.59 → 0.45 | 2.72 → 2.35 | 0.77 → 0.0 | 2.97 → 0.0 | 22.92 → 22.26 |
| 31 | Follower | 0.94 → 0.18 | 2.06 → 1.53 | 0.77 → 0.0 | 2.84 → 0.0 | 27.86 → 26.32 |
| 41 | Leader | 1.71 → 0.26 | 2.67 → 2.26 | 0.67 → 0.0 | 2.06 → 0.01 | 20.36 → 18.69 |
| 41 | Follower | 1.29 → 0.24 | 2.48 → 1.95 | 0.5 → 0.0 | 1.09 → 0.0 | 24.15 → 25.56 |

## B. Fertige GLB (bekleidet + Dance Heels + Bodenkalibrierung der Heels)

| Clip | Rolle | Stand-Sohle über Boden Mittel cm | p95 cm | Stand-Ferse Mittel cm | Ferse p95 cm | Eindringen Mittel cm | Eindringen max cm | Stand-Rutschen cm/s | Knie-Winkelgeschw. p99 °/Frame | max °/Frame |
|---|---|---|---|---|---|---|---|---|---|---|
| 01 | Leader | 1.02 → 0.31 | 1.97 → 0.85 | 3.31 → 2.72 | 6.19 → 5.32 | 0.42 → 0.1 | 0.92 → 0.18 | 13.6 → 8.89 | 6.5 → 8.08 | 7.56 → 10.0 |
| 01 | Follower | 0.25 → 0.41 | 1.17 → 2.16 | 0.54 → 0.6 | 1.94 → 2.5 | 1.32 → 0.99 | 3.58 → 3.95 | 16.53 → 19.59 | 8.29 → 9.17 | 10.1 → 13.54 |
| 06 | Leader | 0.51 → 1.01 | 1.44 → 2.81 | 1.43 → 1.79 | 5.22 → 4.22 | 0.84 → 0.56 | 3.62 → 1.55 | 13.18 → 12.78 | 9.01 → 8.07 | 12.04 → 11.37 |
| 06 | Follower | 0.31 → 0.12 | 1.17 → 0.82 | 0.49 → 0.3 | 2.7 → 2.18 | 1.67 → 2.01 | 3.19 → 3.61 | 11.39 → 14.31 | 8.49 → 7.26 | 13.26 → 10.52 |
| 17 | Leader | 0.53 → 0.85 | 1.5 → 2.49 | 1.22 → 1.47 | 5.67 → 4.29 | 0.82 → 0.73 | 3.1 → 2.26 | 16.77 → 18.81 | 9.53 → 9.11 | 12.02 → 14.92 |
| 17 | Follower | 0.31 → 0.37 | 1.39 → 1.75 | 0.76 → 0.76 | 4.54 → 3.28 | 1.58 → 1.63 | 4.55 → 4.13 | 19.35 → 26.31 | 8.43 → 7.46 | 12.85 → 14.66 |
| 23 | Leader | 0.76 → 0.84 | 1.75 → 2.82 | 2.25 → 2.31 | 9.42 → 8.19 | 0.53 → 0.46 | 1.69 → 1.08 | 15.1 → 15.89 | 9.12 → 8.9 | 12.98 → 16.17 |
| 23 | Follower | 0.29 → 0.16 | 1.18 → 1.11 | 1.33 → 1.01 | 6.61 → 5.47 | 1.49 → 1.82 | 3.96 → 4.07 | 22.63 → 28.76 | 9.06 → 8.08 | 15.12 → 11.78 |
| 31 | Leader | 0.22 → 0.74 | 1.1 → 2.52 | 1.18 → 1.6 | 7.69 → 6.77 | 0.86 → 0.52 | 4.51 → 2.55 | 20.34 → 26.31 | 10.96 → 10.66 | 16.27 → 14.1 |
| 31 | Follower | 0.32 → 0.23 | 1.34 → 1.33 | 1.34 → 1.07 | 6.65 → 6.16 | 1.66 → 1.8 | 4.63 → 5.05 | 28.52 → 32.51 | 10.08 → 8.3 | 13.55 → 13.65 |
| 41 | Leader | 0.31 → 0.72 | 1.3 → 2.71 | 1.41 → 1.76 | 7.95 → 7.0 | 0.97 → 0.99 | 3.61 → 2.72 | 20.2 → 24.27 | 10.61 → 9.37 | 13.57 → 11.74 |
| 41 | Follower | 0.24 → 0.45 | 1.33 → 2.04 | 0.71 → 0.92 | 4.34 → 3.72 | 1.8 → 1.68 | 5.23 → 4.81 | 24.37 → 34.66 | 10.65 → 9.15 | 16.21 → 19.46 |

Alle 24 GLBs (12 unkomprimiert bekleidet, 12 Meshopt) sind gültige glTF-2.0-Dateien mit 0 nicht-endlichen Werten.

## Befund

* Auf der Konverter-Ausgabe (Tabelle A) wirkt die Glättung wie geplant: Die Stand-Sohle sinkt im Mittel von etwa 1–2 cm auf etwa 0,1–0,45 cm, das Eindringen in den Boden verschwindet (max. 0,01 cm), und das Rutschen im Stand sinkt bei 11 von 12 Clip/Rolle-Kombinationen.
* In der fertigen GLB (Tabelle B) kommt ein großer Teil davon nicht an. `add_dance_heels.py` kalibriert jeden Tänzer vertikal über das 10. Perzentil der Vorfußhöhe in seinen eigenen Standphasen. Nach der Glättung liegt diese Kalibrierung bei fast allen Tänzern um etwa 0,5–1,9 cm anders. Außerdem reicht die Schuh-/Absatzgeometrie 1–7 cm unter die Körper-Sohle, und dieser Abstand hängt von der Fußneigung ab (Follower 06 links: −7,2 cm). Die Follower stehen oft auf dem Ballen, der Absatz bzw. die Schuhspitze liegt dann unter y = 0.
* Ergebnis in Tabelle B: gemischt. Klar besser ist Leader 01 (Sohle 1,02 → 0,31 cm, Eindringen max. 0,92 → 0,18 cm, Rutschen 13,6 → 8,9 cm/s). Bei den anderen Clips steigt die Stand-Sohlenhöhe teils, das Eindringen der Follower bleibt bei 3–5 cm, und das Rutschen im Stand steigt bei den Followern.
* Die Knie-Winkelgeschwindigkeit p99 sinkt bei 9 von 12 Kombinationen; das Maximum steigt bei einigen um 1–3 °/Frame (Übergänge am Standphasen-Rand). Knie-Polrichtung: keine Umklapper (0 Vorzeichenwechsel der Polrichtung).

## Empfehlungen für das Tuning

1. Bodenbezug mit dem Heels-Schritt abstimmen: entweder die Fußglättung nach `add_dance_heels.py` auf der fertigen GLB anwenden (Schuhsohle und Absatz sind dann bekannt), oder die Bodenkalibrierung der Heels für geglättete Clips auf denselben Wert wie vorher festsetzen. Letzteres wäre eine Änderung an `add_dance_heels.py`, die Marko freigeben müsste.
2. Zielhöhe pro Fuß aus der Schuhgeometrie ableiten statt Körper-Sohle = 0, besonders für Follower auf dem Ballen.
3. Die One-Euro-Glättung der Beinrotationen schwächer stellen oder nur auf die Fußziele anwenden: In den Varianten ohne Rotationsglättung (`nosmooth`, `ikonly`) war das Stand-Rutschen deutlich geringer (01 Follower 14,6 statt 19,6 cm/s; 31 Follower 28,4 statt 32,5 cm/s).
4. Stand-Erkennung: Bei 06 Follower links wurde kaum eine Standphase erkannt, weil dieser Fuß fast immer deutlich höher ist als der rechte (evtl. Capture-Problem oder Fußspitzen-Stand). Visuell prüfen.
