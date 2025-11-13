#lang racket 

;; ----- taller 2 ----------;;
;; Carlos Alejandro Dominguez Renderos 00116822 ;;

;;=======================================================;;

;; Ejercicio 1 ;; 
;; Entrada: Entrada: '(3 -2 7 0 -5 9) ;;

(define (contar-positivos xs)
  (length (filter positive? xs)))

(displayln "1) numeros positivos :")
(contar-positivos '(3 -2 7 0 -5 9)) 
(newline)

;;=====================================================;;

;; Ejercicio 2 ;;
;;Entrada: Entrada: '(1 2 3 4 5 6 7 8).
;;Salida esperada: Salida esperada: '(4 16 36 64). ;;

(define (cuadrados-pares xs)
  (map (lambda (x) (* x x))
       (filter even? xs)))

(displayln "2) Cuadrados pares :")
(cuadrados-pares '(1 2 3 4 5 6 7 8)) 
(newline)

;;=====================================================;;

;; Ejercicio 3 ;;
;;Entrada: Entrada: n = 5.;;
;;Salida esperada: Salida esperada: 120.;;

(define (fact n)
  (cond [(or (= n 0) (= n 1)) 1]  
        [else (* n (fact (sub1 n)))])) 

(displayln "3) factorial de un numero:")
(fact 5) 
(newline)

;;=====================================================;;

;; Ejercicio 4 ;;
;;Entrada: Entrada: '(2 3 4).;;
;;Salida esperada: Salida esperada: '(8 27 64).;;

(define (cubos xs)
  (map (lambda (x) (* x x x)) xs))

(displayln "numeros elevados al cubo:")
(cubos '(2 3 4))
(newline)

;;=====================================================;;

;; Ejercicio 5 ;;
;;Entrada: Entrada: '(1 2 3 4 5 6 7).;;
;;Salida esperada: Salida esperada: 16.;;

(define (suma-impares xs)
  (foldl + 0 (filter odd? xs)))

(displayln "5) suma de impares:")
(suma-impares '(1 2 3 4 5 6 7))
(newline)

;;=====================================================;;

;; Ejercicio 6 ;;
;;Entrada: Entrada: '(5 9 -3 2).;;
;;Salida esperada: Salida esperada: #t (contiene negativos).;;

(define (hay-negativos? xs)
  (ormap (lambda (x) (< x 0)) xs))

(displayln "6) numeros negativos:")
(hay-negativos? '(5 9 -3 2)) 
(newline)

;;=====================================================;;

;; Ejercicio 7 ;;
;;Entrada: Entrada: '(1 2 3 4).;;
;;Salida esperada: Salida esperada: '(1 3 6 10).;;

(define (suma-acumulada xs)
  (define acc
    (foldl (lambda (x p)
             (define last (car p))    
             (define outs (cdr p))     
             (define s (+ last x))  
             (cons s (cons s outs)))   
           (cons 0 '())                
           xs))
  (reverse (cdr acc)))                  

(displayln "7) suma acumulada:")
(suma-acumulada '(1 2 3 4))
(newline)


;;=====================================================;;

;; Ejercicio 8 ;;
;;Entrada: Entrada: '("Hola" " " "Mundo").;;
;;Salida esperada: Salida esperada: "Hola Mundo".;;

(define (concat-cadenas xs)
  (foldl string-append "" xs))

(displayln "8) concatenacion:")
(concat-cadenas '("Hola" " " "Mundo")) 
(newline)


;;=====================================================;;

;; Ejercicio 9 ;;
;;Entrada: Entrada: '(3 6 8 2 10). ;;
;;Salida esperada: Salida esperada: '(12 16 20). ;;

(define (doble-mayores-a-5 xs)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) xs)))

(displayln "9) lista doble mayor a 5:")
(doble-mayores-a-5 '(3 6 8 2 10)) 
(newline)

;;=====================================================;;

;; Ejercicio 10 ;;
;;Entrada: Entrada: '(1 2 3 4).;;
;;Salida esperada: Salida esperada: '(4 3 2 1).;;

(define (invertir xs)
  (foldl (lambda (x acc) (cons x acc)) '() xs))

(displayln "10) lista invertida: ")
(invertir '(1 2 3 4)) 
(newline)

;;=====================================================;;

;; Ejercicio 11 ;;
;;Entrada: Entrada: Función cuadrado y lista '(1 2 3 4).;;
;;Salida esperada: Salida esperada: '(1 4 9 16).;;

(define (aplicar-a-lista f xs)
  (map f xs))

(define (cuadrado x) (* x x))

(displayln "11) funcion como parametro: ")
(aplicar-a-lista cuadrado '(1 2 3 4)) ; => '(1 4 9 16)
(newline)

;; Ejercicio 12 ;;
;;Entrada: Entrada: '(3 8 10 4 9 2 7).;;
;;Salida esperada: Salida esperada: 8.5.;;

(define (promedio-mayores-a-5 xs)
  (define mayores (filter (lambda (x) (> x 5)) xs))
  (cond [(null? mayores) 0.0]
        [else
         (define suma (foldl + 0 mayores))
         (define n    (length mayores))
         (exact->inexact (/ suma n))]))

(displayln "11) combinacion de multiples funciones:")
(promedio-mayores-a-5 '(3 8 10 4 9 2 7)) 
(newline)

