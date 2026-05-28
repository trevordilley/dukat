> 🌐 [English](README.md) | [Español](README.es.md)

# Descripción
Conversor de archivos de definición de TypeScript a declaraciones de Kotlin

Esto requiere JRE 1.6+ para ejecutarse. Genera archivos Kotlin que son compatibles con Kotlin 1.1+ (las declaraciones
generadas se prueban contra la última versión estable del compilador)

# Cómo instalar

La forma más sencilla de usarlo es instalar la última versión desde [npm](https://www.npmjs.com/package/dukat):
```shell
npm install -g dukat
```

# Uso

```shell
dukat [<opciones>] <archivos d.ts>
```

donde las opciones posibles incluyen:
```shell
    -p  <nombreDePaqueteCalificado>  nombre del paquete para el archivo generado (por defecto filename.d.ts se renombra a filename.d.kt)
    -m  String                       usa este valor como valor de la anotación @file:JsModule cada vez que aparezca dicha anotación
    -d  <ruta>                       directorio de destino para los archivos con declaraciones convertidas (por defecto las declaraciones se generan en el directorio actual)
    -v, -version                     imprime la versión
```

# Cómo configurar y compilar

1. clona este proyecto
  ```shell
  # en plataformas basadas en Windows, establece lo siguiente: `git config core.autocrlf true`
  git clone <url de este proyecto>
  ```

2. compila

 ```shell
 ./gradlew build
 ```

3. (opcional) Ejecuta las pruebas unitarias

```shell
./gradlew test -Pdukat.test.failure.always
```

# Cambios recientes

### [0.0.20] - 10 de octubre de 2019
 Con esta versión, el objetivo idl ya no es experimental. Sin embargo, su enfoque principal sigue siendo el mismo:
 generar la stdlib para las siguientes versiones de Kotlin/JS.

 - [idl] soporte para tipos de registro (record types), espacios de nombres parciales
 - [idl] mejoras menores para mixins y enums
 - [idl] ([#124](https://github.com/Kotlin/dukat/issues/124)) mostrar siempre el modificador de visibilidad public de acuerdo con [KEEP-45](https://github.com/Kotlin/KEEP/issues/45)
 - Traducir Pick<T, K> a Any (en caso de que T sea en realidad un parámetro de tipo)
 - [#129 - Falla al traducir parámetros genéricos con valores por defecto cuando dichos valores no son parámetros de tipo](https://github.com/Kotlin/dukat/issues/129)

#### [0.0.19] - 30 de septiembre de 2019
 - [Alias con espacios de nombres perdidos en la traducción](https://github.com/Kotlin/dukat/issues/119)
 - Escapado correcto para entidades en cláusulas de herencia y parámetros de restricción
 - Cualquier método toString sin parámetros es una sobrescritura (override)
 - [La información de los parámetros genéricos se pierde para las lambdas en los tipos](https://github.com/Kotlin/dukat/issues/118)
   Soporte para parámetros genéricos con valores por defecto que apuntan a otros parámetros genéricos

[ver el CHANGELOG completo](https://github.com/Kotlin/dukat/blob/master/CHANGELOG.md)

# Enlaces útiles

- [Definiciones de tipos de TypeScript](https://github.com/DefinitelyTyped/DefinitelyTyped)
