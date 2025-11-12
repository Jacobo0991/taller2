#lang racket

;; Ejercicio 1 - Contar elementos positivos

( define (contar-positivo lista) 
    (length ( filter (lambda (x) (> x 0)) lista)))

;; Ejercicio 2 - Generar lista de cuadrados pares

( define (cuadrados-pares lista) 
    ( map (lambda (x) (* x x)) (filter (lambda (x) (= (modulo x 2) 0)) lista)))

;; Ejercicio 3 - Calcular el factorial de un número
(define (factorial n)
  (if (<= n 1)
      1
      (* n (factorial (- n 1)))))

;; Ejercicio 4 - Elevar cada número al cubo
(define (cubo lista)
    (map (lambda (x) (expt x 3)) lista ))

;; Ejercicio 5 - Sumar elementos impares
(define (sumar-impares lista)
    (foldl + 0 (filter (lambda (x) (= (modulo x 2) 1)) lista)))

;; Ejercicio 6 - Determinar si una lista tiene negativos
(define (tiene-negativos lista) 
(ormap (lambda (x) (< x 0)) lista))

;; Ejercicio 7 - Calcular suma acumulada de una lista
(define (suma-acumulada lista)
  (reverse
   (foldl
    (lambda (x acc)
      (cons (+ x (if (null? acc) 0 (car acc))) acc))
    '()
    lista)))

;; Ejercicio 8 - Concatenar listas
(define (concatena-lista lista)
    (foldl (lambda (x acc) (string-append acc x)) "" lista))

;; Ejercicio 9 - Doblar mayores a 5
(define (doble-cinco lista)
    (map (lambda (x) (* x 2)) (filter (lambda (x) (> x 5)) lista)))

;; Ejercicio 10 - Invertir una lista
(define (invertir-lista lista)
  (foldl (lambda (x acc) (cons x acc)) '() lista))

;; Ejercicio 11 - Función como parámetro
(define (aplicar-funcion f lista)
  (map f lista))

;; Ejercicio 12 - Promedio mayores 5
(define (promedio lista) 
    (exact->inexact (/ (foldl + 0 (filter (lambda (x) (> x 5) )lista)) (length (filter (lambda (x) (> x 5) )lista)))))

(displayln "1) Contar elementos positivos")
(displayln (contar-positivo '(3 -2 7 0 -5 9)))
(newline)

(displayln "2) Lista de cuadrados pares")
(displayln (cuadrados-pares '(1 2 3 4 5 6 7 8)))
(newline)

(displayln "3) Generar el factorial de un número")
(displayln (factorial 5))
(newline)

(displayln "4) Elevar una lista al cubo")
(displayln (cubo  '(2 3 4)))
(newline)

(displayln "5) Sumar elementos impares")
(displayln (sumar-impares  '(1 2 3 4 5 6 7)))
(newline)

(displayln "6) Verificar si una lista tiene un elemento negativo")
(displayln (tiene-negativos '(5 9 -3 2)))
(newline)

(displayln "7) Suma acumulativa de una lista")
(displayln (suma-acumulada '(1 2 3 4)))
(newline)

(displayln "8) Concatenar listas")
(displayln (concatena-lista '("Hola" " " "Mundo")))
(newline)

(displayln "9) Doblar elementos mayores a 5")
(displayln (doble-cinco '(3 6 8 2 10)))
(newline)

(displayln "10) Invertir el orden de una lista")
(displayln (invertir-lista '(1 2 3 4)))
(newline)

(define (cuadrado x)
  (* x x))
(displayln "11) Aplicar una función a cada elemento de una lista")
(displayln (aplicar-funcion cuadrado '(1 2 3 4)))
(newline)

(displayln "12) Promedio de los mayores a 5")
(displayln (promedio '(3 8 10 4 9 2 7)))
(newline)
