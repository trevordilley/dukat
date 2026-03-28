# Descripción
Convertidor de archivos de definición de TypeScript a declaraciones de Kotlin

Requiere JRE 1.6+ para ejecutarse. Genera archivos Kotlin compatibles con Kotlin 1.1+ (las declaraciones generadas
se prueban con la última versión estable del compilador)

# Cómo instalar

La forma más sencilla de usar es instalar la última versión desde [npm](https://www.npmjs.com/package/dukat):
```shell
npm install -g dukat
```

# Uso

```shell
dukat [<opciones>] <archivos d.ts>
```

donde las opciones posibles incluyen:
```shell
    -p  <nombrePaqueteCalificado>      nombre del paquete para el archivo generado (por defecto filename.d.ts se renombra a filename.d.kt)
    -m  String                         usar este valor como anotación @file:JsModule siempre que dicha anotación aparezca
    -d  <ruta>                         directorio de destino para archivos con declaraciones convertidas (por defecto las declaraciones se generan en el directorio actual)
    -v, -version                       imprimir versión
```

# Cómo configurar y compilar

1. clonar este proyecto
  ```shell
  # en plataformas basadas en Windows configurar lo siguiente: `git config core.autocrlf true`
  git clone <url de este proyecto>
  ```

2. compilar

 ```shell
 ./gradlew build
 ```

3. (opcional) Ejecutar pruebas unitarias

```shell
./gradlew test -Pdukat.test.failure.always
```

# Cambios Recientes

### [0.0.20] - 10 de octubre de 2019
 Con esta versión, el objetivo idl ya no es experimental. Sin embargo, su enfoque principal sigue siendo el mismo:
 generar la biblioteca estándar para las siguientes versiones de Kotlin/JS.

 - [idl] soporte para tipos record, espacios de nombres parciales
 - [idl] mejoras menores para mixins y enums
 - [idl] ([#124](https://github.com/Kotlin/dukat/issues/124)) siempre mostrar el modificador de visibilidad public de acuerdo con [KEEP-45](https://github.com/Kotlin/KEEP/issues/45)
 - Traducir Pick<T, K> a Any (en caso de que T sea realmente un parámetro de tipo)
 - [#129 - Error al traducir parámetros genéricos con valores predeterminados cuando dichos valores no son parámetros de tipo](https://github.com/Kotlin/dukat/issues/129)

#### [0.0.19] - 30 de septiembre de 2019
 - [Alias con espacios de nombres se pierden en la traducción](https://github.com/Kotlin/dukat/issues/119)
 - Escapado correcto para entidades en cláusulas de herencia, parámetros de restricción
 - Cualquier método toString sin parámetros es override
 - [La información de parámetros genéricos se pierde para lambdas en tipos](https://github.com/Kotlin/dukat/issues/118)
   Soporte para parámetros genéricos con valores predeterminados que apuntan a otros parámetros genéricos

[ver CHANGELOG completo](https://github.com/Kotlin/dukat/blob/master/CHANGELOG.md)

# Enlaces útiles

- [Definiciones de tipos de TypeScript](https://github.com/DefinitelyTyped/DefinitelyTyped)
