# Audio samples – sources and licences

All files in this folder are from the **Versilian Community Sample Library (VCSL)** by Versilian Studios LLC,
https://github.com/sgossner/VCSL (commit c1ea7bcc3c7309650ab0da9d15c9cd1fbc4a4c7e), released under
**CC0 1.0 Universal** (public domain dedication; no attribution required, credited here anyway).
Converted to mono 16-bit WAV at 22.05 kHz with macOS afconvert; nothing else was changed.

| File | VCSL source file | Licence |
|---|---|---|
| clave.wav | Idiophones/Struck Idiophones/Claves/Claves1_Hit_v2_rr1_Mid.wav | CC0 1.0 |
| conga-open.wav | Membranophones/Struck Membranophones/Conga/Conga_HitN_v2_rr1_Sum.wav | CC0 1.0 |
| conga-muted.wav | Membranophones/Struck Membranophones/Conga/Conga_HitFM_v1_rr1_Sum.wav | CC0 1.0 |
| tumba-open.wav | Membranophones/Struck Membranophones/Conga/Tumba_HitN_v2_rr1_Sum.wav | CC0 1.0 |
| cowbell-open.wav | Idiophones/Struck Idiophones/Cowbells/Cowbell1_Hit_v3_rr1_Mid.wav | CC0 1.0 |
| cowbell-muted.wav | Idiophones/Struck Idiophones/Cowbells/Cowbell1_Muted_v2_rr1_Mid.wav | CC0 1.0 |
| guiro-long.wav | Idiophones/Struck Idiophones/Guiro/Guiro_Fast_rr1_Mid.wav | CC0 1.0 |
| guiro-short.wav | Idiophones/Struck Idiophones/Guiro/Guiro_Hit_rr1_Mid.wav | CC0 1.0 |
| bongo-high.wav | Membranophones/Struck Membranophones/Bongos/BongoH_Hit1_v2_rr1_Mid.wav | CC0 1.0 |
| bongo-low.wav | Membranophones/Struck Membranophones/Bongos/BongoL_Hit1_v2_rr1_Mid.wav | CC0 1.0 |

## Synthesized in Web Audio (no recordings)

- **Timbales** (cáscara on the shell): VCSL has no timbales, so the shell click is band-passed noise plus a short
  triangle tone (InstrumentPlayer.shell).
- **Bass** (tumbao) and **piano** (montuno placeholder): oscillators with envelopes (InstrumentPlayer.bass / piano).

Nothing in Salsa Studio is taken from Salsa 360 (Salsa Vida); the patterns are own transcriptions of the standard
salsa patterns.

## Count voice (German and Spanish) — ElevenLabs "Lily" (since 2026-12-26)

Files: count-de/count-1.wav ... count-de/count-8.wav ("eins", "zwei", "drei", "vier", "fünf", "sechs", "sieben", "acht") and
count-es/count-1.wav ... count-es/count-8.wav ("uno", "dos", "tres", "cuatro", "cinco", "seis", "siete", "ocho").

Source: generated with the **ElevenLabs** text-to-speech API, voice **Lily** (voice id pFZP5JQG7iQjIQuC4Bku, a premade
ElevenLabs voice), model **eleven_multilingual_v2**, language code de / es, one request per word ("Eins.", ... "Ocho."),
voice settings stability 0.65, similarity 0.8, style 0, speaker boost on, speed 1.15. Use of the generated audio is
governed by the ElevenLabs terms of the account's plan.

Processing (offline, Python numpy/scipy + ffmpeg): decoded to mono 22.05 kHz; leading silence cut (first 5 ms window above
2 % of the peak, 2 ms pre-roll, 1.5 ms fade-in); trailing silence cut (last window above 1.5 % of the peak + 25 ms);
words longer than 0.40 s shortened with pitch-preserving ffmpeg atempo (German "sieben" 1.115x; Spanish "cinco" and
"seis" 1.135x, "siete" 1.365x); 30 ms cosine fade-out; each clip normalised to an active RMS of -17 dB with a peak
ceiling of -1 dBFS. Written as mono 16-bit WAV at 22.05 kHz (the format the player loads). All 16 clips are between
0.306 s and 0.416 s long, with leading silence between 1.5 ms and 6.6 ms.

The previous sets (German: Lingua Libre / Sebastian Wallroth, CC0; Spanish: "Numbers in Spanish" by sergeeo, Freesound,
CC BY 3.0) were replaced and are backed up outside the repository.
