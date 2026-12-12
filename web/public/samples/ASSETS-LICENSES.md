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

## Count voice (German, "eins" ... "acht")

Files: count-de/count-1.wav ... count-de/count-8.wav. Source: **Lingua Libre** recordings by **Sebastian Wallroth**
on Wikimedia Commons, each **CC0** (checked via the Commons API, extmetadata License = cc0, on 2026-12-12).

| File | Commons page | Direct URL | Licence |
|---|---|---|---|
| count-de/count-1.wav | https://commons.wikimedia.org/wiki/File:LL-Q188_(deu)-Sebastian_Wallroth-eins.wav | https://upload.wikimedia.org/wikipedia/commons/5/5c/LL-Q188_%28deu%29-Sebastian_Wallroth-eins.wav | CC0 |
| count-de/count-2.wav | https://commons.wikimedia.org/wiki/File:LL-Q188_(deu)-Sebastian_Wallroth-zwei.wav | https://upload.wikimedia.org/wikipedia/commons/5/5d/LL-Q188_%28deu%29-Sebastian_Wallroth-zwei.wav | CC0 |
| count-de/count-3.wav | https://commons.wikimedia.org/wiki/File:LL-Q188_(deu)-Sebastian_Wallroth-drei.wav | https://upload.wikimedia.org/wikipedia/commons/d/db/LL-Q188_%28deu%29-Sebastian_Wallroth-drei.wav | CC0 |
| count-de/count-4.wav | https://commons.wikimedia.org/wiki/File:LL-Q188_(deu)-Sebastian_Wallroth-vier.wav | https://upload.wikimedia.org/wikipedia/commons/a/a3/LL-Q188_%28deu%29-Sebastian_Wallroth-vier.wav | CC0 |
| count-de/count-5.wav | https://commons.wikimedia.org/wiki/File:LL-Q188_(deu)-Sebastian_Wallroth-fünf.wav | https://upload.wikimedia.org/wikipedia/commons/7/7c/LL-Q188_%28deu%29-Sebastian_Wallroth-f%C3%BCnf.wav | CC0 |
| count-de/count-6.wav | https://commons.wikimedia.org/wiki/File:LL-Q188_(deu)-Sebastian_Wallroth-sechs.wav | https://upload.wikimedia.org/wikipedia/commons/9/90/LL-Q188_%28deu%29-Sebastian_Wallroth-sechs.wav | CC0 |
| count-de/count-7.wav | https://commons.wikimedia.org/wiki/File:LL-Q188_(deu)-Sebastian_Wallroth-sieben.wav | https://upload.wikimedia.org/wikipedia/commons/5/53/LL-Q188_%28deu%29-Sebastian_Wallroth-sieben.wav | CC0 |
| count-de/count-8.wav | https://commons.wikimedia.org/wiki/File:LL-Q188_(deu)-Sebastian_Wallroth-acht.wav | https://upload.wikimedia.org/wikipedia/commons/e/e0/LL-Q188_%28deu%29-Sebastian_Wallroth-acht.wav | CC0 |

Processing (offline, Python wave module + macOS afconvert): resampled to mono 16-bit 22.05 kHz; leading silence cut
(onset = first 5 ms window above 5 % of the peak envelope, 3 ms pre-roll kept, 3 ms fade-in); trailing silence cut
(last window above 3 % of the peak + 20 ms) with a 60 ms cosine fade-out. No tail cap: the longest words (eins 0.84 s,
sieben 0.69 s) would be cut audibly at 0.45 s, so they may overlap the next beat, fading out. Loudness: RMS normalised
to 0.15 with a peak ceiling of 0.95 (eins, fünf, acht are peak-limited and a little quieter).

## Count voice (Spanish) — "Numbers in Spanish" by sergeeo (CC BY 3.0)

Files: count-es/count-1.wav ... count-es/count-8.wav ("uno", "dos", "tres", "cuatro", "cinco", "seis", "siete", "ocho"; female voice).

**Attribution (required by CC BY 3.0):** Spanish count voice: "Numbers in Spanish" by sergeeo
(https://freesound.org/people/sergeeo/sounds/177270/), licensed under CC BY 3.0
(https://creativecommons.org/licenses/by/3.0/). Cut into per-count clips and loudness-normalized.

The clips were cut from the **Freesound HQ preview** (MP3) of that recording (uno to diez, about 15.3 s). Processing (offline,
ffmpeg silencedetect + Python): the eight words were located by silence detection (-38 dB) and identified by their position in the
sequence; each was cut out, resampled to mono 16-bit 22.05 kHz WAV (same format as the German set), leading silence cut
(onset = first 5 ms window above 5 % of the peak envelope, 3 ms pre-roll, 3 ms fade-in), trailing silence cut (last window
above 3 % of the peak + 20 ms) with a 60 ms cosine fade-out, RMS normalised to 0.15 with a peak ceiling of 0.95 (like the German
clips). Durations: uno 0.557 s, dos 0.612 s, tres 0.522 s, cuatro 0.502 s, cinco 0.587 s, seis 0.701 s, siete 0.557 s,
ocho 0.532 s (all under 0.85 s). The earlier macOS text-to-speech placeholders were removed. Not copied from Salsa 360.
