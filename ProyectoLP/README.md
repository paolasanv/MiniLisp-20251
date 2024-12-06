# Proyecto final: MiniLisp
### Lenguajes de programación 
### 2025-1



> del Valle Vera Nancy Elena

> Martínez Hidalgo Paola Mildred

> Sánchez Victoria Leslie Paola

**Requisitos**

Tener instalado GHC, Cabal y Happy

**Ejecución**

Para ejecutar el intérprete, seguir los siguientes pasos:

1. Dentro de la carpeta src abrir la terminal

2. Escribir lo siguiente:

 _chmod +x repl.sh_ (para cambiar los permisos de ejecución) y después _./repl.sh_

O alternativamente:

 _runhaskell --ghc-arg='-package array' --ghc-arg='-package transformers' Repl.hs_  

**Video**

Link:  https://youtu.be/SeSZZ-npTzM?si=ylZ3zD_ZoJakMtSO



**Notas especiales**

El intérprete permite evaluar expresiones e inferir sus tipos. 

	> <expr>    (Para interpretar la expresión)
	> :t <expr> (Para obtener el tipo de una expresión)
	> :q        (Para salir)



Algunos ejemplos:

	$ ./repl.sh 
	Mini-Lisp. Bienvenido :)
	> :t (string #|h #|e #|l #|l #|o) 
	type string
	> 1.1786e-5
	1.1786e-5
	> (let ([a 10] [b 20] [c 30]) (let ([sum (+ a b c)]) (/ sum 3)))
	20.0
	> :t (+ (* 2 55.2) (add1 2.88) (/ (sqrt 2) #t))
	Error de tipos

