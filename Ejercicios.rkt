#lang racket/base
" Estudiante: Mariana Gonzalez Sanabria"


;-----------------1. Funcion Factorial ------------------------------

(define (factorial num)
  (cond
    ((= num 0) 1)                   ;  Si el numero es 0, el resultado es 1
    (else (* num (factorial (- num 1)))))) ; Calcula recursivamente el factorial

;-----------------2. Funcion Fibonacci-------------------------------

 (define (fibonacci num)
  (cond
    ((<= num 2) 1)                 ; Si el numero es menor o igual a 2, el resultado es 1
    (else (+ (fibonacci (- num 1)) (fibonacci (- num 2))))))   ; calcula recursivamente fibonacci,suma los resultados de los dos nÃomeros anteriores

;-----------------3. Funcion Miembro lista ------------------------
(define (miembro? x lista)
  (cond [(null? lista) #f]
    [(equal? x (car lista)) #t]
    [else (miembro? x (cdr lista))]))  ; Llama la funcion buscar con el elemento y la lista como argumentos


;----------------4. Funcion Eliminar Elem Lista ---------------------

(define (eliminar x lista)
  (cond
    [(null? lista) '()]                               
    [(equal? x (car lista)) (eliminar x (cdr lista))] 
    [else (cons (car lista) (eliminar x (cdr lista)))])) 


;----------------5. Funcion Quicksort ------------------------
(define (Pivote lista)
  (car lista))

(define (Mayores ele lista)
  (cond ((null? lista) lista)
   ((>= (car lista) ele) (cons (car lista) (Mayores ele (cdr lista))))
                        (else (Mayores ele (cdr lista)))))

(define (Menores ele lista)
  (cond ((null? lista) lista)
  ((> ele (car lista)) (cons (car lista) (Menores ele (cdr lista))))
                        (else (Menores ele (cdr lista)))))

(define (Quicksort lista)
  (cond ((null? lista) lista)
        (else (QS_Aux (Pivote lista) (cdr lista)))))

(define (QS_Aux Piv lista)
  (append(Quicksort (Menores Piv lista))
         (list Piv)
         (Quicksort (Mayores Piv lista))))

;---------------6. Funcion automovil -------------------------

(define (automovil atributos valores)
  (define (automovil-aux atrs vals)
    (if (null? atrs) '() ;si la lista de atributos esta vacia, retorna una lista vacia
        (cons (list (car vals) (car atrs)) ;; Construye una lista que contiene el par (valor, atributo) actual
              (automovil-aux (cdr atrs) (cdr vals))))) ;llama funcion aux con el resto de las listas de atributos y valores
  (automovil-aux atributos valores))

;--------------7. Funcion Eliminar elem arbol ---------------------

(define (eliminar-elemento-arbol elemento arbol)
  (cond
    ((null? arbol) '())
    ((= elemento (car arbol))
     (cond
       ((and (null? (cadr arbol)) (null? (caddr arbol))) '())
       ((null? (cadr arbol)) (caddr arbol))
       ((null? (caddr arbol)) (cadr arbol))
       (else
        (eliminar-con-sucesor (cadr arbol) (caddr arbol)))))
    (else
     (list (car arbol)
           (eliminar-elemento-arbol elemento (cadr arbol))
           (eliminar-elemento-arbol elemento (caddr arbol))))))

;auxiliar que elimina el sucesor menor y lo pone como nuevo nodo
(define (eliminar-con-sucesor izq der)
  (cons (encontrar-menor-elemento der)
        (list izq
              (eliminar-elemento-arbol (encontrar-menor-elemento der) der))))

;encuentra el menor elemento 
(define (encontrar-menor-elemento arbol)
  (cond
    ((null? (cadr arbol)) (car arbol)) 
    (else (encontrar-menor-elemento (cadr arbol)))))



;----------8. Funcion Recorrer Grafo ------------

(define (concatenar l1 l2)
  (cond
    ((null? l1) l2)
    (else (cons (car l1) (concatenar (cdr l1) l2)))))

;; obtener vecinos de un nodo 
(define (vecinos nodo grafo)
  (cond
    ((null? grafo) '())
    ((equal? (caar grafo) nodo) (cadar grafo))
    (else (vecinos nodo (cdr grafo)))))

;; BFS 
(define (bfs grafo inicio)
  (define (bfs-aux cola visitados)
    (cond
      ((null? cola) visitados)
      ((member (car cola) visitados) 
       ; si ya visitado, sigue con resto de la cola
       (bfs-aux (cdr cola) visitados))
      (else
       ;si no visitado, agrega nodo a visitados y vecinos al final de la cola
       (bfs-aux (concatenar (cdr cola) (vecinos (car cola) grafo))
                (cons (car cola) visitados)))))
  (reverse (bfs-aux (list inicio) '())))


;-------------9. Funcion  Longitud lista --------------

; Longitud / Recursion de pila
(define (longitud-pila lista)
  (cond
    ((null? lista) 0) ; si la lista es nula retorne el resultado
    (else (+ 1 (longitud-pila (cdr lista))))))

; Longitud / Recursion de cola
(define (longitud-cola lista)
  (define (longitud-aux lista resultado) 
    (cond
      ((null? lista) resultado) ; si la lista es nula retorna el resultado
      (else (longitud-aux (cdr lista) (+ 1 resultado))))) ; corta la lista, agrega uno al resultado y regresa a la funcion aux
  (longitud-aux lista 0))
