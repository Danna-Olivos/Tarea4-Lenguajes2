{-# LANGUAGE LinearTypes #-}

import Unsafe.Coerce (unsafeCoerce)

sumLin :: Int %1 -> Int -> Int
sumLin = unsafeCoerce (+)


{-Ejercicio 1.
En lenguajes como Rust, podemos pedir prestada una parte de una tupla y modificarla directamente
en la memoria. En Haskell, podemos simular exactamente el mismo comportamiento utilizando
Tipos Lineales y el Estilo de Paso de Continuaciones (CPS).-}

{-
    // Codigo en Rust a simular :
    fn mutar_primero ( tupla : & mut (i32 , i32 ) ) {
    let x = & mut tupla .0; // Prestamo
    * x = * x + 10; // Modificacion
    // El prestamo termina y la tupla se reconstruye sola .
    }
-}

{-Para hacer esto en Haskell sin perder información, debes destruir la tupla y devolver una función
para armarla de vuelta.
Sustituye el undefined en la siguiente función:
-}

prestarPrimero :: (a, b) %1 -> (a, a %1 -> (a, b))
prestarPrimero (x, y) = (x, \x' -> (x', y))

mutarTupla :: (Int, Int) %1 -> (Int, Int)
mutarTupla tupla =
  case prestarPrimero tupla of
    (x, devolucion) -> devolucion (sumLin x 10)


{-Ejercicio 2.
A veces necesitamos modificar dos partes de una estructura al mismo tiempo.
    // Codigo en Rust
    fn mutar_ambos ( tupla : & mut (i32 , i32 ) ) {
    let ref_x = & mut tupla .0;
    let ref_y = & mut tupla .1;
    * ref_x += 1;
    * ref_y += 2;
    }
-}

{-Implementa la siguiente función, la cual nos permite dividir una tupla en dos recursos inde-
pendientes y exige ambos para poder recuperarse:-}

prestarAmbos :: (a, b) %1 -> (a, b, a %1 -> b %1 -> (a, b))
prestarAmbos (x, y) = (x, y, \x' y' -> (x', y'))

{-Luego, escribe la función que demuestra su uso sumándole 1 y 2 a los respectivos elementos:-}
mutarAmbos :: (Int, Int) %1 -> (Int, Int)
mutarAmbos tupla =
  case prestarAmbos tupla of
    (x, y, devolucion) -> devolucion (sumLin x 1) (sumLin y 2)

{-Ejercicio 3.
Implementa una versión insegura de prestarAmbos. Es decir, utiliza exactamente el mismo tipo
pero sin %1.-}

prestarAmbosInseguro :: (a, b) -> (a, b, a -> b -> (a, b))
prestarAmbosInseguro (x, y) = (x, y, \x' y' -> (x', y'))

{-De manera que sea posible ejecutar la siguiente función y obtener un resultado incorrecto:-}

mutarAmbosInseguro :: (Int, Int) -> (Int, Int)
mutarAmbosInseguro tupla =
  case prestarAmbosInseguro tupla of
    (x, y, devolucion) -> devolucion (sumLin x 1) (sumLin y 2)