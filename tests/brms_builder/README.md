# brms Model Builder / Prior Predictive Check — Tests gegen echtes brms

Nicht Teil der Website (eigener Ordner, keine Verlinkung). Braucht R (>= 4.3) mit `brms`, `jsonlite` und Chrome oder Edge.
Für `roundtrip.html` und `run_ppc_tests.R` zusätzlich ein lokaler Webserver im `repo`-Ordner (`py -m http.server 8731`),
weil Builder und PP-Check in iframes über `localStorage` kommunizieren.

| Skript | Prüft |
|---|---|
| `run_builder_tests.R [de\|en] [brm]` | Builder-Code für 16 Familien x 11 Strukturen (Prädiktoren, Polynome, Interaktionen, Random Effects, distributional) gegen `validate_prior()`, `make_stancode()`, `make_standata()`. Mit `brm` zusätzlich 7 kurze echte Fits. Harness: `export_builder.html`. |
| `run_ppc_tests.R [de\|en] [base-url]` | Der vom PP-Check erzeugte Prior-Predictive-Code (Builder -> PP-Check importiert, plus PP-Check-eigene σ-/ν-/Intercept-Prior-Familien) gegen dieselben brms-Funktionen. Harness: `export_ppc.html`. |
| `roundtrip.html` (im Browser, `?html=en` für EN) | Builder -> PP-Check -> Builder: Familie, Prädiktoren, Polynomgrade, Interaktionen, Priors, Random Effects und distributionale Parameter müssen den Rundweg unverändert überstehen. Ergebnis als Base64-JSON in `#out`. |

Hinweis zu den Harness-Seiten: Die Builder-Zustandsvariablen (`FAMILY`, `predictorNames`, `inters`, `userPriors` …) sind
`let`-Variablen der Seite und müssen per `window.eval(...)` gesetzt werden — eine Zuweisung `w.predictorNames = …` legt nur eine
wirkungslose window-Eigenschaft an.
