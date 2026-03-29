# Beschreibung
Konverter von TypeScript-Definitionsdateien zu Kotlin-Deklarationen

Hierfuer wird JRE 1.6+ benoetigt. Es werden Kotlin-Dateien generiert, die mit Kotlin 1.1+ kompatibel sind (generierte Deklarationen
werden gegen die neueste stabile Compiler-Version getestet)

# Installation

Der einfachste Weg ist die Installation der neuesten Version ueber [npm](https://www.npmjs.com/package/dukat):
```shell
npm install -g dukat
```

# Verwendung

```shell
dukat [<Optionen>] <d.ts Dateien>
```

wobei moegliche Optionen folgende sind:
```shell
    -p  <qualifizierterPaketName>      Paketname fuer die generierte Datei (standardmaessig wird dateiname.d.ts in dateiname.d.kt umbenannt)
    -m  String                         diesen Wert als @file:JsModule-Annotationswert verwenden, wann immer eine solche Annotation vorkommt
    -d  <Pfad>                         Zielverzeichnis fuer Dateien mit konvertierten Deklarationen (standardmaessig werden Deklarationen im aktuellen Verzeichnis generiert)
    -v, -version                       Version ausgeben
```

# Einrichtung und Build

1. Dieses Projekt klonen
  ```shell
  # Auf Windows-basierten Plattformen Folgendes setzen: `git config core.autocrlf true`
  git clone <diese Projekt-URL>
  ```

2. Bauen

 ```shell
 ./gradlew build
 ```

3. (Optional) Unit-Tests ausfuehren

```shell
./gradlew test -Pdukat.test.failure.always
```

# Letzte Aenderungen

### [0.0.20] - 10. Oktober 2019
 Mit dieser Version ist das IDL-Ziel nicht mehr experimentell. Der Hauptfokus bleibt jedoch derselbe:
 die Generierung der Standardbibliothek fuer kommende Versionen von Kotlin/JS.

 - [idl] Unterstuetzung fuer Record-Typen, partielle Namensraeume
 - [idl] Kleinere Verbesserungen fuer Mixins und Enums
 - [idl] ([#124](https://github.com/Kotlin/dukat/issues/124)) Oeffentlichen Sichtbarkeitsmodifikator immer anzeigen gemaess [KEEP-45](https://github.com/Kotlin/KEEP/issues/45)
 - Pick<T, K> zu Any uebersetzen (falls T tatsaechlich ein Typparameter ist)
 - [#129 - Uebersetzung generischer Parameter mit Standardwerten schlaegt fehl, wenn solche Werte keine Typparameter sind](https://github.com/Kotlin/dukat/issues/129)

#### [0.0.19] - 30. September 2019
 - [Aliase mit Namensraeumen gehen bei der Uebersetzung verloren](https://github.com/Kotlin/dukat/issues/119)
 - Korrektes Escaping fuer Entitaeten in Vererbungsklauseln, Constraint-Parametern
 - Jede toString-Methode ohne Parameter ist ein Override
 - [Generische Parameterinformationen gehen bei Lambdas in Typen verloren](https://github.com/Kotlin/dukat/issues/118)
   Unterstuetzung fuer generische Parameter mit Standardwerten, die auf andere generische Parameter verweisen

[Vollstaendiges CHANGELOG anzeigen](https://github.com/Kotlin/dukat/blob/master/CHANGELOG.md)

# Nuetzliche Links

- [TypeScript-Typdefinitionen](https://github.com/DefinitelyTyped/DefinitelyTyped)
