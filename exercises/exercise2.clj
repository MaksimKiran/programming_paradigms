;; Аудиториски вежби број 2
;; Дефинирање на сопствени функции. Предикати,
;; Релациони, Логички и Контролни функции

(defn hello [] "Hello there!")
(hello)

(defn increment [n] (+ n 1))
(increment 5)

(defn replaceFirst [x l] (cons x (rest l)))
(replaceFirst 'z '(b a b a))

;Zadachi:
;; 
;; 1. Да се дефинира функција rastojanie која прима 4 аргументи: првите 2 аргумента се
;; координати на една точка, а вторите 2 аргумента се координати на друга точка во R2
;; .
;; Функцијата како резултат треба да го врати растојанието помеѓу двете точки, т.е. (rastojanie 1
;; 1 5 4) --> 5


; we use euclidean distance formula: sqrt(sum(square(difference)))
(defn rastojanie [x1 y1 x2 y2]
  (Math/sqrt (+ (Math/pow (- x2 x1) 2) (Math/pow (- y2 y1) 2))))

(rastojanie 1 1 5 4)

;; 2. Дефинирај функција pravoagolnik која како резултат враќа листа од периметар и
;; плоштина на правоаголник за дадена должина на двете страни,
;; т.е. (pravoagolnik 2 3) --> (10 6) . Да се претпостави дека секогаш ќе се внесуваат валидни
;; должини на страни.

(defn pravoagolnik [a b]
  (list "Perimeter: " (+ (* 2 a) (* 2 b)) "Area: " (* a b)))

(pravoagolnik 2 3)

;; 3. Дефинирај функција nazad која враќа две копии од листа каде секоја од нив е превртената
;; оригинална листа, т.е (nazad '(a b c)) --> (c b a c b a) 

(defn nazad [l]
  (concat (reverse l) (reverse l)))

(nazad '(a b c))

;; 4. Дефинирај функција snoc која додава даден аргумент на крај од листата (втор аргументлиста), 
;; т.е. (snoc 'x '(a b c)) --> (a b c x)
;; 

(defn snoc [x l]
  (reverse (cons x (reverse l))))

(snoc 'x '(a b c))


;; 5. Дефинирај функција rotator која ги ротира елементите од дадена листа за едно место во
;; десно, т.е. (rotator '(a b c d e f g h i j k l m n o p)) --> (p a b c d e f g h i j k l m n o)

(defn rotator [l]
  (cons (last l) (reverse (rest (reverse l)))))

(rotator '(a b c d e f g h i j k l m n o p))


;; Relacioni funkcii (comparsion operators / functions)

;; Site vrednosti koi ne se nil ili false se TOCHNI. Znachi se delat na netochni (nil, false) i tochni (se ostanato)

(<= 7 9)
(== 7 6)
(== 7 7)

(= 7 7)

;; ==  za broevi, = za proizvolen tip na podatoci

;; checks whether objects point to same place in memory
(identical? '(a b c) '(a b c))

(def x '(a b c))
(identical? x x)
(identical? 5 5)

;; checks whether values are equal
(= '(a b c) '(a b c))

(empty? '(a b c))
(empty? '())
(empty? '(()))

;; checks whether an argument has value nil
(nil? nil)
(nil? '())
(nil? (empty? '(a b c)))

(symbol? 'A)
(symbol? 2)

(number? 'A)
(number? 2)

(list? '(a b c))
(list? 5)
(list? 'A)

;; 6. Дефинирај функција dane која за даденти три аргументи проверува дали првиот е симбол,
;; вториот е број, а третиот листа, и резултатот го враќа во листа со три елемента. 
;; 

(defn dane [a b c]
  (list (symbol? a) (number? b) (list? c)))

(dane 'A 2 '(a b c))
(dane 1 2 3)
(dane 'A 'B 'C)

;; Kontrolni funkcii

;; (if <logicki-izraz> <izraz-za-tocno> <izraz-za-netocno>)

(if (= 1 3) (+ 1 3) (- 3 1))
(if (= 1 1) (+ 1 3) (- 3 1))

;; cond: povekjekraten if-then-else izraz
;; (cond
;;   (= 1 2) '(1 = 2)
;;   (= 1 3) '(1 = 3)
;;   :else '(ova e tocno))

(cond
  (symbol? 'A) '(mhm)
  (= 1 3) '(nuhuh)
  :else '(drugo))

(cond
  (symbol? 6) '(mhm)
  (= 1 3) '(nuhuh)
  :else '(drugo))

;; 7. Дефинирај функција – предикат pald, која работи со еден аргумент – листа и проверува
;; дали листатa е палиндром. Ако листата е палиндром враќа true, а ако не е враќа false.


;; list must be equal to its reverse
(defn pald [l]
  (= l (reverse l)))

(pald '(a b a))
(pald '(a b b a))
(pald '(a b c))
(pald '(8))

;; 8. Дефинирај функција lastlist со еден аргумент. Ако аргументот е листа, функцијата го враќа
;; последниот елемент од листата (во листа). Ако е симбол го враќа симболот (во листа), а ако е
;; празна листа враќа nil.
;; Пример:
;; > (lastlist '(a b)) --> (b)
;; > (lastlist 'a) --> (a)
;; > (lastlist ())--> nil

(defn lastlist [arg]
  (cond
    (symbol? arg) (list arg)
    (empty? arg) nil
    (list? arg) (list (last arg)) 
    ))


(lastlist '(a b)) 
(lastlist 'a)
(lastlist ())

;; 9. Дефинирај функција make_list со еден аргумент. Ако аргументот е симбол го става
;; симболот во листа, ако е листа ја остава каква што е, ако е празна листа враќа nil.
;; Пример:
;; > (make_list 'a) --> (a)
;; > (make_list '(a b c)) --> (a b c)
;; > (make_list ())--> nil

(defn make_list [arg]
  (cond 
    (symbol? arg) (list arg) 
    (empty? arg) nil
    (list? arg) arg ))

(make_list 'a)
(make_list '(a b c))
(make_list ())

;; Logicki funkcii

;; not – Прифаќа еден аргумент кој може да е било кој израз. Ако изразот враќа вредност false
;; (или пак nil) тогаш not ќе врати true и обратно.

;; and – Прифаќа произволен број на аргументи и ги анализира од лево кон десно. Ако сите
;; аргументи имаат логички „точна“ вредност (вредност различна од false и различна од nil) ја
;; враќа вредноста на крајниот аргумент, а во спротивно ја враќа првата логички „неточна“
;; вредност (false или nil) . Повикана без аргументи враќа true.

;; or – Прифаќа произволен број на аргументи и ги анализира од лево кон десно. Ако сите
;; аргументи имаат вредност false или nil ја враќа вредноста на крајниот аргумент. Инаку, ја
;; враќа вредноста на првиот логички „точен“ аргумент (аргумент со вредност различна од false
;;                                                              и различна од nil) . Повикана без аргументи враќа nil.


;; 10. Дефинирај функција delenje со два аргументи, која враќа резултат од делење на првиот
;; аргумент со вториот (ако аргументите се броеви и вториот е различен од 0). Ако операцијата
;; не е можна враќа nil.
;; Пример:
;; > (delenje 6 3) --> 2
;; > (delenje 6 '(a)) --> nil
;; > (delenje 6 0) --> nil

(defn delenje [a b]
  (if (and (number? a) (number? b) (not (= b 0))) (/ a b) nil)
  )

(delenje 6 3)
(delenje 6 '(a))
(delenje 6 0)
