;; Аудиториски вежби број 1
;; Вовед во Clojure. Симболи, листи и функции

(quote (Ova e lista))
(def X (quote (Ova e lista)))
X

(first '((B C A) A B C))
(rest '((B C A) A B C))

(def Glava (first '(A B C D)))
Glava

;Example 1 A) and B)

;A) (10 (20 30))
(def x 10)
(def y 20)
(def z 30)
(cons x (cons (cons y (cons z nil)) nil))
;B
(cons 'x (cons (cons 'y (cons 'z nil)) nil))

(list 'x 'y 'z)
(list x y z)

(list x (list y z))

(list 'A '(1 2 3))

(def TE '(NA SITE))
TE
(list 'ZDRAVO TE)
(cons 'ZDRAVO TE)

; Zadachi:

;1) Користејќи ги атомите A, B, C и nil да се формира ((А (B)) B C)
;; • со CONS

(cons (cons 'A (cons (cons 'B nil) nil)) (cons 'B (cons 'C '())))
(cons 'B (cons 'C '()))
(cons 'A (cons (cons 'B nil) nil))

;; • со LIST

(list '(A (B)) 'B 'C)

;; 2. За дадени 2 листи, да се врати трета која ќе содржи 2 елемента – главите на
;; листите

(def list1 '(A B C))
(def list2 '(1 2 3))

(first list1)
(first list2)
(list (first list1) (first list2))

;; 3. За дадена листа и аргумент број, да се врати листа со 4 члена: главата на
;; влезната листа, вториот член, аргументот и четвртиот член од листата.

;'(A B C D) 3
;output: A B 3 D

(list (first '(A B C D)) (first (rest '(A B C D))) 100 (first (rest (rest '(A B C D)))))

;; 4. За дадена нумеричка листа да се врати производот на првиот, третиот и
;; петтиот член.

;(1 2 3 4 5)
;output: 1 * 3 * 5 = 15

(first (rest (rest (rest (rest '(1 2 3 4 5)))))) ;fifth element
(first (rest (rest '(1 2 3 4 5)))) ;third element
(first '(1 2 3 4 5)) ;first element

(* (first (rest (rest (rest (rest '(1 2 3 4 5)))))) (first (rest (rest '(1 2 3 4 5)))) (first '(1 2 3 4 5)))

;; 5. Испитај ја функцијата на (concat x y), (reverse x), (last x) .
;; 
(concat '(1 2 3) '(4 5 6))
(concat '(A) '(1 2 3))
(concat [1 2 3] [4 5 6])
(reverse '(1 2 3))
(last '(1 2 3))

;; 6. За дадена листа, да се врати за резултат „палиндром“. Пример: за (1 2 3 4) -->
;; (1 2 3 4 3 2 1)

(concat '(1 2 3 4) (rest (reverse '(1 2 3 4))))

(defn palindrom [l] 
  (concat l (rest (reverse l))) 
  )

(palindrom '(1 2 3 4))


