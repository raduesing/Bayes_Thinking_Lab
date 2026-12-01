# Server-Läufe (lange Tests ohne Zeitlimit)

Skripte in diesem Ordner brauchen nur R (≥ 4.3) mit `brms` + Stan (kein Chrome, kein Tool-HTML) und sind für
lange Läufe auf einem Server gedacht. Alle schreiben Zwischenstände in einen Ausgabeordner; eine abstürzende Variante
stoppt die anderen nicht.

## `brms_condiv_diagnose.R` — brms-Code für das bedingte Instrument

**Warum:** Der vom Golem Builder erzeugte brms-Code für ein bedingtes Instrument (`Z | W`, Beispiel „Distanz | Region“)
hat lokal keine brauchbare Schätzung geliefert (2 Ketten × 800 Iterationen: −144, SD 152 statt 2,5; ein Lauf mit
4 × 2000 Iterationen war nach 25 Minuten nicht fertig). Das Skript vergleicht fünf Varianten und zeigt, welche robust ist:

| Variante | Inhalt |
|---|---|
| E | Kontrolle: einfaches Instrument (Einheitsskala), derselbe Code-Typ wie im Tool — soll schnell und korrekt laufen |
| A | wie vom Tool erzeugt (Rohdaten, flache Priors, `rescor = TRUE`) |
| B | dieselben Daten standardisiert (z-Werte), Koeffizient zurückgerechnet |
| C | Rohdaten mit schwach informativen Priors |
| D | manuelles 2SLS-Bayes (Vergleich) |

**Start:**

```
Rscript brms_condiv_diagnose.R                          # N = 4000, 4 Ketten x 2000 Iterationen
N=1000 CHAINS=2 ITER=1000 Rscript brms_condiv_diagnose.R # kleiner
SMOKE=1 Rscript brms_condiv_diagnose.R                   # nur Funktionstest (Kontrolle E, wenige Minuten)
nohup Rscript brms_condiv_diagnose.R > condiv.log 2>&1 &   # im Hintergrund auf dem Server
```

Umgebungsvariablen: `N`, `CHAINS`, `ITER`, `CORES` (Standard = `CHAINS`), `SEED`, `OUT` (Ausgabeordner, Standard `condiv_out`).

**Ergebnis:** `condiv_out/ergebnisse.csv` (Zeit, Schätzer, SD, Abweichung in SD, Rhat, ESS, Divergenzen, Treedepth-Treffer), `log.txt`
und je Variante der Fit als `.rds`. Gesund ist: Rhat < 1,01, keine Divergenzen, Schätzer innerhalb weniger SD um 2,5.
Bitte `ergebnisse.csv` und `log.txt` zurückschicken — daraus ergibt sich, ob der Tool-Code angepasst (z. B. Standardisierung
oder Prior-Hinweis) oder der brms-Block für bedingte Instrumente entfernt wird.
