# Textanalyse von Verfassungsschutzberichten

Begleitcode einer Masterarbeit zur quantitativen Analyse des Sprachgebrauchs in Berichten über Links- und Rechtsextremismus. Das Projekt verbindet korpusbasierte Textanalyse, statistische Modelle und Visualisierungen in R.

## Methoden

- Aufbereitung lemmatisierter Texte und Auswahl nach Wortarten
- Wörterbuchanalysen und relative Worthäufigkeiten
- Keyness und Kookkurrenzen
- Negativ-Binomial-Regressionen mit zeitlichen Interaktionen
- Untersuchung von Wortvektoren mit t-SNE und Clustering

## Aufbau

| Pfad | Inhalt |
| --- | --- |
| `Skripte/Analysen/` | Textanalysen, Regressionsmodelle und Wortvektoranalysen |
| `Skripte/Visualisierung/` | Abbildungen und Tabellen für einzelne Auswertungskapitel |
| `Daten/` | Aufbereitete Daten, Sprachverarbeitungsobjekte, Wortlisten und gespeicherte Modelle |

## Orientierung im Code

| Analyse | Einstieg |
| --- | --- |
| Tokenzahlen | [TokenAnzahl.R](Skripte/Analysen/TokenAnzahl.R) |
| Wörterbuchhäufigkeiten | [Relative_Häufigkeiten.R](Skripte/Analysen/Relative_Häufigkeiten.R) |
| Wortgebrauch im Zeitvergleich | [Keyness.R](Skripte/Analysen/Keyness.R) |
| Wortumfelder | [Kookkurrenzen.R](Skripte/Analysen/Kookkurrenzen.R) |
| Regressionen | [reg_model_links.R](Skripte/Analysen/reg_model_links.R), [reg_model_rechts.R](Skripte/Analysen/reg_model_rechts.R) |
| Wortvektorvisualisierung | [tsne_links.R](Skripte/Analysen/tsne_links.R), [tsne_rechts.R](Skripte/Analysen/tsne_rechts.R) |

## Ausführungsumgebung

Die Skripte wurden als Forschungsworkflow in R entwickelt. Zu den verwendeten Paketen gehören `quanteda`, `quanteda.textstats`, `quanteda.textplots`, `dplyr`, `stringr`, `ggplot2`, `MASS`, `DescTools`, `text2vec` und `Rtsne`. Weitere Abhängigkeiten stehen am Anfang der jeweiligen Skripte.

Relative Dateipfade beziehen sich auf das Arbeitsverzeichnis des jeweiligen Skriptordners. Analyseskripte erwarten beispielsweise `Skripte/Analysen/` als Arbeitsverzeichnis und greifen über `../../Daten/` auf die gespeicherten Eingaben zu.

## Reproduzierbarkeit

Das Repository dokumentiert einen Forschungsstand. Es enthält aufbereitete Daten und Modelle, aber keinen vollständigen automatisierten Ablauf von den Originaldokumenten bis zu allen Ergebnissen. Paketversionen sind bislang nicht festgeschrieben; einige Skripte setzen zuvor erzeugte R-Objekte voraus.

Der Tabellenexport `Stargazer_Reg_Tabs.R` lädt die Regressionen aus `Skripte/Analysen/`. Er ist aus dem Arbeitsverzeichnis `Skripte/Visualisierung/` auszuführen. Ein vollständiger Durchlauf aller Textanalysen in einer frischen R-Session ist noch nicht gewährleistet.

## Test des Tabellenworkflows

Der Test benötigt `MASS`, `DescTools`, `dplyr` und `stargazer`. Er berechnet die Regressionen anhand der vorhandenen Tabellen und erzeugt sechs LaTeX-Tabellen in einem temporären Verzeichnis:

```bash
Rscript tests/test_regression_tables.R
```

Die Dateien unter `Daten/` bleiben als Eingaben für die vorhandenen Analysen erhalten.
