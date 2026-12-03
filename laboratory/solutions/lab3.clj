;; 1

(defn suma_site [l]
  (cond
    (empty? l) 0
    (integer? (first l)) (+ (first l) (suma_site (rest l)))
    (list? (first l)) (+ (suma_site (first l)) (suma_site (rest l)))
    :else (suma_site (rest l))))

(suma_site '(1 (2 a) (3 (4))))
(suma_site '(a (b) c))
(suma_site '())
(suma_site '(10 (-2 (5 (1))) 4))

;; 2: Flatten

(defn izramni [l]
  (cond
    (empty? l) nil
    (list? (first l)) (concat (izramni (first l)) (izramni (rest l)))
    :else (cons (first l) (izramni (rest l)))))

(izramni '(a (1 b) (2 (c 3))))
(izramni '((x) y (z)))
(izramni '())
(izramni '(((a)) (b (c (d)))))

;; 3: Keep n

(defn zadrziN
  ([n l] (zadrziN n l 0))
  ([n l counter]
   (cond
     (empty? l) nil
     (>= counter n) nil
     (list? (first l)) (cons (zadrziN n (first l) 0) (zadrziN n (rest l) (inc counter)))
     :else (cons (first l) (zadrziN n (rest l) (inc counter))))))

(zadrziN 2 '((1 2 3 4) ((a b c) d e) (5 6 7)))
(zadrziN 2 '((1 2 3) (4 5 6)))
;; Expected output vo primerite e netochen t.e. ne se konzistentni primerite. 
;; Dokolku se bara najnadvoreshnata lista isto taka da e kastrena, togash ova reshenie e tochno.
;; Dokolku ne se bara najnadvoreshnata lista da e kastrena, togash ne se konzistentni primerite.
(zadrziN 1 '((a b c) (x y)))
(zadrziN 3 '())

(defn dodadi_dva2 [x y v]
  (for [p v] (conj (conj p x) y)))

(dodadi_dva2 'x 'y '[[1 2] [a b]])

(defn dodadi_dva [x y v]
  (cond
    (empty? v) []
    :else (conj (dodadi_dva x y (rest v)) (conj (first v) x y))))

(conj [1 2 3] [4 5])

(dodadi_dva 'x 'y '[[1 2] [a b]])

;; 5

(defn sistem2x2 [a1 b1 c1 a2 b2 c2]
  (let [D (- (* a1 b2) (* a2 b1))]
    (cond
      (not= D 0) [(/ (- (* c1 b2) (* c2 b1)) D) (/ (- (* a1 c2) (* a2 c1)) D)]
      :else "Nema edinstveno reshenie")))

(sistem2x2 2 1 5 1 -1 1)
(sistem2x2 1 2 3 2 4 6)
(sistem2x2 1 1 4 1 -1 2)
(sistem2x2 2 4 1 1 2 3)

