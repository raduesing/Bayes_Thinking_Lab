# Golem Builder — Tests gegen dagitty und echtes R

Diese Tests schützen `Golem_Builder.html` (DE) vor stillen Fehlern. Sie sind **nicht** Teil der Website
(eigener Ordner, keine Verlinkung) und brauchen R (≥ 4.3) mit den Paketen
`dagitty`, `V8`, `jsonlite`, `glmmTMB`, `AER`, `car`, `ggdag`, `posterior`; für `--brms`/`full` zusätzlich `brms` + Stan,
sowie Chrome oder Edge (für den Code-Export-Test, headless).

```
Rscript run_all.R           # alles, Standardgröße (ca. 5–10 min)
Rscript run_all.R quick     # Schnelltest nach einer Änderung (ca. 1–2 min)
Rscript run_all.R full      # große Stichproben + echte brms-Fits (30+ min)
```

Unter Windows: `"C:\Program Files\R\R-4.3.1\bin\Rscript.exe" run_all.R quick` (R ist nicht im PATH).
Exit-Code 0 = alles in Ordnung. Jedes Skript lässt sich auch einzeln starten:
`Rscript test_adjustment.R <html> <N> <seed>` (Standard: `../../Golem_Builder.html`).

## Was geprüft wird

| Skript | Prüft | Orakel |
|---|---|---|
| `test_adjustment.R` | `findAdjustmentSets()` (minimale **und** alle gültigen Sets), `findDirectAdjustmentSets()`, Prüfmodus `checkAdjustmentSet()` (total + direkt) auf Zufalls-DAGs mit/ohne Latente | `dagitty::adjustmentSets`, `isAdjustmentSet`, `dseparated` |
| `test_instruments.R` | bedingte Instrumente `Z \| W` (Anzeige; Code nur wenn Backdoor unmöglich und kein einfaches Instrument) müssen dagitty **exakt** treffen; einfache Instrumente (speisen den brms/glmmTMB-Code) dürfen keine Fehlalarme geben und keine Ursache von X übersehen | `dagitty::instrumentalVariables` |
| `test_frontdoor.R` | `detectFrontDoor()` darf nie eine Menge melden, die Pearls Front-Door-Kriterium verletzt (übersehene Mengen werden nur gezählt); `findFrontDoorSets()` (Mengenebene, Anzeige + Code) wird exakt gegen das Orakel geprüft | Pearl-Kriterium über `dagitty::dseparated` |
| `run_export_tests.R` | Alle 9 Beispiele (total + direkt) **plus** Varianten mit binärer Exposition / Poisson / Gamma / Bernoulli-Outcome: im echten Tool generierter R-Code wird in R ausgeführt (Simulation, glmmTMB/IV/Front-Door, Implikationstests, dagitty/ggdag-Code, Power-Code mit kleinem `N_sim`; optional echte brms-Fits). Der geschätzte Effekt muss zum simulierten passen (|Δ| ≤ 4 SE); nicht identifizierbare Effekte müssen im Code gewarnt werden; Implikationstests dürfen auf DAG-konformen Daten nichts „verletzt" melden. | Simulationsparameter des Tools (Pfadkoeffizienten) |

Die ersten drei Skripte ziehen die JS-Funktionen per Klammerzählung aus der HTML-Datei und führen sie in V8 aus
(`helpers.R`); der Export-Test lädt die echte Seite über `export_code.html` (iframe) in headless Chrome und liest den
Code über `--dump-dom` aus.

## Regeln für neue Tests

- **Übersprungene Fälle immer zählen und ausgeben.** Ein früher Testlauf hat wegen eines Parse-Fehlers
  (`paste0(character(0), " [latent]")`) still alle DAGs ohne Latente übersprungen und „0 Abweichungen" gemeldet.
- Die Testskripte sind Beobachter: Gefundene Abweichungen werden im **Tool** korrigiert, nicht im Test
  „weggefiltert" (Ausnahmen sind dokumentiert, z. B. dagitty listet in `instrumentalVariables()` auch Nicht-Ursachen
  von X, das Tool zeigt bewusst nur Ursachen von X).
- Neue Beispiele im Tool → in `export_code.html` unter `EXAMPLES` bzw. `VARIANTS` eintragen.
- Die EN-Version lässt sich über `export_code.html?html=en` laden (Smoke-Test: Generatoren, Syntax, Simulation, Implikationscode); `run_export_tests.R` wertet nur DE aus.
- Die EN-Version (`en/Golem_Builder.html`) ist sonst nicht Ziel dieser Tests; Logikänderungen müssen trotzdem synchron
  gehalten werden (siehe `repo/CLAUDE.md`).

## Bekannte, bewusst nicht als Fehler gewertete Punkte

- `detectFrontDoor()` (einfache serielle/parallele Mediatoren) ist konservativ (siehe Info-Zeile im Test); `findFrontDoorSets()` deckt alle Pearl-Mengen ab und wird exakt gegen das Orakel geprüft. Schätzer-Code für Mengen (Σ aᵢ·bᵢ) gibt es nur bei normalverteilten Mediatoren und Outcome.
- Effekt-Sollwerte (Pfadprodukt) werden nur für lineare Normal-Ketten bzw. direkte Kanten geprüft; sonst steht der
  Fall unter „Nicht gegen einen Sollwert geprüft".
- Wird im Beispiel „Front Door" der *direkte* Effekt gewählt, liefert der Code den Front-Door-Gesamteffekt
  (das DAG hat keine X→Y-Kante; direkter Effekt per Definition 0).
