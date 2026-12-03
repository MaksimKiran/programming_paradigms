;; 1

(defn suma [n]
  (cond
    (= n 1) 1 
    :else (+ n (suma (dec n)))))

(suma 10)
(suma 3)

;; 2

;; 2 ^ 5 = 2 * 2 * 2 * 2 * 2

(defn stepen 
  ([m n] (stepen m n 0))
  ([m n counter]
   (cond
     (= counter n) 1
     :else (* m (stepen m n (inc counter))))))

(stepen 2 4)
(stepen 2 5)

;; 3

;; 1^n + 2^n + ... + m^n

(defn suma_stepen
  ([m n] (suma_stepen m n 1))
  ([m n counter]
   (cond
     (= counter m) (stepen m n)
     :else (+ (stepen counter n) (suma_stepen m n (inc counter))))))

(defn suma_stepen2 [m n] 
  (apply + (map #(stepen % n) (range 1 (inc m)))))

(suma_stepen 3 2)
(suma_stepen2 3 2)
(suma_stepen2 3 3)

;; primer 1:

(defn listsum [l]
  (cond
    (empty? l) 0
    :else (+ (first l) (listsum (rest l)))))

(listsum '(1 2 3 4 5))
(listsum (range 1 11))

;; primer 2:

(defn append1 [l1 l2]
  (cond
    (empty? l1) l2
    :else (cons (first l1) (append1 (rest l1) l2))))

(append1 '(a b) '(1 2))
(append1 '() '(1 2))

;; 4

(defn bratomi [l]
  (cond 
    (empty? l) 0
    (symbol? (first l)) (+ 1 (bratomi (rest l)))
    :else (bratomi (rest l))))

(bratomi '(a b c))
(bratomi '(a (b) (c)))
(bratomi '(a (b (c))))
(bratomi '())

;; 5

(defn element [a l]
  (cond
    (empty? l) false
    (= (first l) a) true
    :else (element a (rest l))))

(element '1 '(1 2 3))
(element 'a '(1 2 3))
(element 'a '(1 (a) 3))
(element '1 '())

;; 6

(defn namali
  ([l] (namali l 0))
  ([l currsum]
   (cond
     (empty? l) (list currsum)
     (number? (first l)) (cons (- (first l) 2) (namali (rest l) (+ currsum (- (first l) 2))))
     :else (namali (rest l) currsum)
     
     )))

(namali '(3 4 5))
(namali '(2 a 4))
(namali '())
(namali '(5 (1 2) 4))

;; 7

(defn parenbr [l]
  (cond 
    (empty? l) nil
    (even? (first l)) (cons (first l) (parenbr (rest l)))
    :else (parenbr (rest l))))

(parenbr '(1 -3 4 5 -2))
(parenbr '(1 3))
(parenbr '())

;; 8

;; base cases: if meet divisor, then its true, if you reached the bound that means its false

(defn prost 
  ([n] (prost n (int (Math/sqrt n))))
  ([n bound]
   (cond
     (< n 2) false
     (= bound 1) true
     (integer? (/ n bound)) false
     :else (prost n (dec bound)))))

(prost 5)
(prost 10)
(prost 3)
(prost 2)
(prost 1)
(prost 0)
(prost 22)
(prost 17)



