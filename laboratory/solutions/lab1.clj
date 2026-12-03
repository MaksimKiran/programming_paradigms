;; Лаб 1
;; 
;; За дадена листа l (со најмалку 5 елементи) и аргумент број n, 
;; напишете функција izdvoj [l n] (или израз) која враќа листа со 4 члена: 
;; главата на влезната листа, третиот член од листата, аргументот n и петтиот член 
;; од листата (користејќи ги функциите first и rest).
;;   


(defn izdvoj [l n]
  (list (first l) (nth l 2) n (nth l 4)))

(defn izdvoj2 [l n]
  (list (first l) (first (rest (rest l))) n (first (rest (rest (rest (rest l))))))
  )

(izdvoj '(a b c d e f) 100)
(izdvoj2 '(a b c d e f) 100)

;; Дефинирајте функција ogledalo [l] која за дадена листа l враќа нова „огледална“ листа
;; која почнува со превртената листа l, а продолжува со сите елементи од оригиналната
;; листа l освен нејзиниот прв елемент.
;; 
;; Пример:
;; (ogledalo '(1 2 3 4)) --> (4 3 2 1 2 3 4)

(defn ogledalo [l]
  (concat (reverse l) (rest l)))

(ogledalo '(1 2 3 4))

;; Дефинирајте функција sredina_i_kvadrat која прима 4 аргументи [x1 y1 x2 y2] (координати на две точки во R2) и како
;; резултат враќа листа со 3 елементи: x-координатата на средната точка помеѓу нив, 
;; y-координатата на средната точка помеѓу нив и квадратот на растојанието помеѓу двете точки.

;; Формули:
;; 
;; xm = (x1 + x2) / 2
;; ym = (y1 + y2) / 2
;; d2 = (x2 - x1)2 + (y2 - y1)2
;; Пример:
;; (sredina_i_kvadrat 1 2 5 6) --> (3 4 32.0)


(defn sredina_i_kvadrat [x1 y1 x2 y2]
  (let [xm (/ (+ x1 x2) 2) ym (/ (+ y1 y2) 2) x (- x2 x1) y (- y2 y1) dm (+ (* x x) (* y y))]
    (list xm ym dm)))

(sredina_i_kvadrat 1 2 5 6)


;; Дефинирајте функција firstlist со еден аргумент користејќи ја контролната функција cond.
;; Ако аргументот е непразна листа, функцијата го враќа првиот елемент од листата (во листа). 
;; Ако аргументот е симбол, враќа листа со две копии од симболот, а ако е празна листа враќа nil.
;; 
;; Пример:
;; (firstlist '(a b c)) --> (a)
;; (firstlist 'k) --> (k k)
;; (firstlist '()) --> nil

(defn firstlist [arg]
  (cond
    (and (list? arg) (not-empty arg)) (list (first arg))
    (symbol? arg) (list arg arg)
    (empty? arg) nil))

(firstlist '(a b c))
(firstlist 'k) 
(firstlist '())

;; Дефинирајте функција proveri_tipovi која за четири дадени аргументи [a b c d] проверува дали првиот е број,
;; вториот е празна секвенца,
;; третиот е симбол, а четвртиот е листа, и резултатот го враќа во листа со четири логички елементи (true или false).
;;
;; Пример:
;; (proveri_tipovi 15 '() 'x '(a b)) --> (true true true true)

(defn proveri_tipovi [a b c d]
  (list (number? a) (and (seq? b) (empty? b)) (symbol? c) (list? d)))

(proveri_tipovi 15 '() 'x '(a b))



