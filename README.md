# Descripcion
Convertidor de archivos de definicion de TypeScript a declaraciones de Kotlin

Esto requiere JRE 1.6+ para ejecutarse. Genera archivos Kotlin que son compatibles con Kotlin 1.1+ (las declaraciones
generadas se prueban contra la ultima version estable del compilador)

# Como instalar

La forma mas sencilla de usar es instalar la ultima version desde [npm](https://www.npmjs.com/package/dukat):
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
    -m  String                         usar este valor como anotacion @file:JsModule siempre que dicha anotacion aparezca
    -d  <ruta>                         directorio de destino para archivos con declaraciones convertidas (por defecto las declaraciones se generan en el directorio actual)
    -v, -version                       imprimir version
```

# Como configurar y compilar

1. clonar este proyecto
  ```shell
  # en plataformas basadas en Windows establecer lo siguiente: `git config core.autocrlf true`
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

### [0.0.20] - 10 de Octubre, 2019
 Con esta version, el objetivo idl ya no es experimental. Su enfoque principal sigue siendo el mismo, sin embargo:
 generar stdlib para las siguientes versiones de Kotlin/JS.

 - [idl] soporte para tipos de registro, espacios de nombres parciales
 - [idl] mejoras menores para mixins y enumeraciones
 - [idl] ([#124](https://github.com/Kotlin/dukat/issues/124)) siempre mostrar el modificador de visibilidad publica de acuerdo con [KEEP-45](https://github.com/Kotlin/KEEP/issues/45)
 - Traducir Pick<T, K> a Any (en caso de que T sea en realidad un parametro de tipo)
 - [#129 - Fallo al traducir parametros genericos con valores predeterminados cuando dichos valores no son parametros de tipo](https://github.com/Kotlin/dukat/issues/129)

#### [0.0.19] - 30 de Septiembre, 2019
 - [Alias con espacio de nombres perdidos en la traduccion](https://github.com/Kotlin/dukat/issues/119)
 - Escape correcto para entidades en clausulas de herencia, parametros de restriccion
 - Cualquier metodo toString sin parametros es override
 - [La informacion de parametros genericos se pierde para lambdas en tipos](https://github.com/Kotlin/dukat/issues/118)
   Soporte para parametros genericos con valores predeterminados que apuntan a otros parametros genericos

[ver CHANGELOG completo](https://github.com/Kotlin/dukat/blob/master/CHANGELOG.md)

# Enlaces utiles

- [Definiciones de tipos de TypeScript](https://github.com/DefinitelyTyped/DefinitelyTyped)
