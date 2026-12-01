;; Аудиториски вежби број 3
;; Рекурзија. Видови рекурзија

(= "zdravo" "zdravo")
(identical? "zdravo" "zdravo")
(identical? '(zdravo) '(zdravo)) ;; ne pokazhuvaat kon isto mesto vo memorija, vrakja false

(defn fact2 [n]
  (cond
    (> n 1) (* n (fact2 (- n 1)))
    (= 1 n) 1
    ))

(defn fact [n]
  (if (== n 0) 
    1
    (* n (fact (- n 1)))))

(fact 4)
(fact2 4)


;; 1. Дефинирај функција suma која работи со 1 аргумент n и ја враќа сумата 1 + 2 + ... + n.
;; Пример:
;; > (suma 3) --> 6
;; > (suma 10) --> 55

;; ke odime od nazad. Ako stigneme do 1, vrati 1.

(defn suma [n]
  (cond 
    (== 0 n) 0
    :else (+ n (suma (- n 1)))))

(suma 3)
(suma 10)

;; Kaj rekurzija razlikuvame matematicka, opashesta rekurzija i listna rekurzija. 

;; Matematicka, opashesta rekurzija


;; naivno
(defn F [n]
  (cond
    (== n 1) 1
    (== n 2) 1
    :else (+ (F (- n 1)) (F (- n 2)))))

(defn pomosna_f [k F_prethodnik F_posleden]
  (if (== k 2)
    F_posleden
    (pomosna_f (- k 1) F_posleden (+ F_prethodnik F_posleden))))

(defn fibonacci [n]
  (pomosna_f n 1 1))

(fibonacci 5)
(fibonacci 55)
(fibonacci 60) 
(fibonacci 90) 

;; 2. Дефинирај функција stepen која за дадени два аргументи m и n враќа m^n.
;; Да се користи експлицитен пренос на состојба (опашеста рекурзија).

;; 2^5 = 2 * 2 * 2 * 2 * 2

(defn stepen
  ([m n] (stepen m n 1))
  ([m n counter]
   (cond
     (== counter n) m
     :else (* m (stepen m n (+ counter 1))))))

(stepen 2 2)
(stepen 2 4)

;; 3. Дефинирај функција suma_stepen која за дадени два аргументи аргументи m и n, ќе ја
;; враќа следната сума: (1^n + 2^n + ... + m^n).
;; ). Да се користи експлицитен пренос на состојба
;; (опашеста рекурзија).

;; suma_stepen 3, 4
;; 1^4 + 2^4 + 3^4

;; (+ 3^4 (+ 2^4 1)) = 81 + 17 = 98

(defn suma_stepen [m n]
  (cond
    (== m 1) 1
    :else (+ (stepen m n) (suma_stepen (- m 1) n))))

(suma_stepen 3 4)

;; Listna rekurzija

(defn listsum [l]
  (cond
    (empty? l) 0
    :else (+ (first l) (listsum (rest l)))))

(listsum '(3 4 5))
(listsum '(10 20 30))

(defn append1 [l1 l2]
  (cond
    (empty? l1) l2
    :else (cons (first l1) (append1 (rest l1) l2))))

(append1 '(a b) '(1 2))
(append1 '() '(1 2))

;; 4. Дефинирај функција bratomi со еден аргумент листа која го враќа бројот на симболи (на
;; прво ниво) на листата.
;; 

(defn bratomi2
  ([l] (bratomi2 l 0))
  ([l counter] 
   (cond
     (empty? l) counter
     (symbol? (first l)) (bratomi2 (rest l) (+ 1 counter))
     :else (bratomi2 (rest l) counter))))


(defn bratomi [l]
  (cond
    (empty? l) 0
    (symbol? (first l)) (+ 1 (bratomi (rest l)))
    :else (bratomi (rest l))))


(bratomi '(a b c))
(bratomi '(a (b) (c))) 
(bratomi '(a (b (c))))
(bratomi '()) 

;; 5. Дефинирај функција element која ќе проверува дали даден атом е елемент на дадена листа.
;; Пример:
;; > (element '1 '(1 2 3)) --> true
;; > (element 'a '(1 2 3)) --> false
;; > (element 'a '(1 (a) 3)) --> false
;; > (element '1 '()) --> false

(defn element [a l]
  (cond
    (empty? l) false
    (= (first l) a) true
    :else (element a (rest l))))

(element '1 '(1 2 3))
(element 'a '(1 2 3))
(element 'a '(1 (a) 3))
(element '1 '())


;; 6. Дефинирај функција namali со еден аргумент – листа, која враќа нова листа на броеви што
;; ги содржи сите броеви од оригиналната листа намалени за 2, а како последен елемент на
;; листата ја додава сумата на новодобиените броеви.
;; Пример:
;; > (namali '(3 4 5)) --> (1 2 3 6)
;; > (namali '(2 a 4)) --> (0 2 2)
;; > (namali '()) --> (0)
;; > (namali '(5 (1 2) 4)) --> (3 2 5)


(defn namali 
  ([l] (namali l 0))
  ([l counter]
   (cond
     (empty? l) (concat l (list counter))
     (number? (first l)) (cons (- (first l) 2) (namali (rest l) (+ counter (- (first l) 2))))
     :else (namali (rest l) counter))))

(namali '(3 4 5))
(namali '(2 a 4))
(namali '())

;; 7. Дефинирај функција parenbr која за дадена листа од цели броеви, враќа листа од парните
;; броеви во оригиналната листа.
;; Пример:
;; > (parenbr '(1 -3 4 5 -2)) --> (4 -2)
;; > (parenbr '(1 3)) --> nil
;; > (parenbr '()) --> nil
;; 

(defn parenbr [l]
  (cond
    (empty? l) nil
    (even? (first l)) (cons (first l) (parenbr (rest l)))
    :else (parenbr (rest l))))

(parenbr '(1 -3 4 5 -2))
(parenbr '(1 3))
(parenbr '())

;; 8. Дефинирај функција prost која за даден аргумент – природен број проверува дали е прост

;; prost: ostatok pri delenje e 0 akko se deli so 1 ili so samiot sebe

(defn prost
  ([n] (prost n (int (Math/sqrt n))))
  ([n bound] 
   (cond
     (< n 2) false
     (= bound 1) true
     (= (rem n bound) 0) false
     :else (prost n (- bound 1)))))


(prost 1)
(prost 3)
(prost 4)
(prost 17)