# Anleitung: So sollen meine R-Hausaufgaben gemacht werden

Kurs: Experimental Design (ETH, HS26), R / Tidyverse / Mixed Models. Ich bin R-Anfänger und arbeite auf einem Mac.

## Ablauf
1. **Zuerst alles lesen:** Aufgabenblatt, Skript/Notebook, Slides, Daten. Fehlt etwas Nötiges (z.B. Daten oder Template), danach fragen.
2. **Selbst lösen und testen:** Code wirklich in R ausführen, von oben bis unten, ohne Fehler. Jede Zahl in den Antworten muss mit dem Output übereinstimmen.
3. **Dann liefern:**
   - die fertige Datei mit den Antworten drin (`.R` oder `.ipynb`, je nach Aufgabe)
   - eine kurze, idiotensichere Anleitung als PDF: was klicken, wo was einfügen, welchen Output man sieht, wie abgeben
   - Antworten im Chat kurz zusammenfassen (Tabelle Q / Punkte / Antwort)

## Code
- **Nur Code aus den Unterlagen** (Template, Aufgabenblatt, Slides, Hinweise in der Frage) oder aus früheren Übungen. Keine fremden Packages, keine "cleveren" Tricks.
- Antworten nach dem Muster des vorhandenen Codes bauen (z.B. bestehenden Block kopieren und minimal anpassen).
- Nichts am restlichen Template ändern, nur die Antwort-Stellen ausfüllen.
- Keine Code-Lösung, die über das hinausgeht, was die Frage verlangt.

## Text-Antworten (sehr wichtig)
- Müssen klingen wie von mir, einem Studenten, **kein AI-Feeling**:
  - Englisch, klein geschrieben, kurze Sätze, oft "so", Apostrophe oft weggelassen ("its", "dont", "thats")
  - einfach und direkt, aber fachlich korrekt
  - nicht perfekt strukturiert, keine Fachbegriffe, die nicht in den Unterlagen vorkommen
  - nicht übertreiben: keine Zusatzinfos, die nicht gefragt sind, nicht zu viele exakte Zahlen
  - aber auch nicht künstlich "menschlich" wirken wollen
- Als `#`-Kommentare direkt unter dem Platzhalter der jeweiligen Frage.

## Abgabe-Varianten
- **R-Script → PDF:** RStudio *File → Compile Report* → HTML → im Browser öffnen → Cmd+P → "Print headers and footers" aus → Save as PDF.
- **JupyterHub (Notebook):** fertiges `.ipynb` in den `Ex*_Submit`-Ordner hochladen (Overwrite), *Kernel → Restart Kernel and Run All Cells*, warten bis alles fertig, speichern, Ordner in Moodle abgeben. Submit-Ordner darf nur das Notebook enthalten.

## Bekannte Fallen
- Code nie aus einem PDF kopieren lassen (Mac verliert Unterstriche) → immer die fertige Datei geben.
- Arbeitsverzeichnis setzen (`setwd`), relative Pfade (`../data/`) prüfen.
- Fehlende Werte: `na.rm = TRUE`.
- Wenn ich ein PDF/Ergebnis schicke: komplett prüfen (Fehler, alle Antworten da, alle Zellen gelaufen) und kurz sagen, ob ich abgeben kann.

## Kommunikation
- Kurz und klar, Schritt für Schritt, für jemanden ohne R-Kenntnisse.
- Deadline im Blick behalten.
