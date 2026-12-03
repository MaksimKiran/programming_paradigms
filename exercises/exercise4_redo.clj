;; 1

(defn brpodlisti [l]
  (cond
    (empty? l) 0
    (list? (first l)) (+ 1 (brpodlisti (first l)) (brpodlisti (rest l)))
    :else (brpodlisti (rest l))))

(brpodlisti '((a) 3 4))
(brpodlisti '(a (3) (4)))
(brpodlisti '(a (3 (4))))
(brpodlisti '())

(defn broevi [l]
  (cond
    (empty? l) nil
    (number? (first l)) (cons (first l) (broevi (rest l)))
    (list? (first l)) (concat (broevi (first l)) (broevi (rest l)))
    :else (broevi (rest l))))

(broevi '(a b c))
(broevi '())
(broevi '(3 (1 2) 4 c))

;; 3: flatten

(defn atomi [l]
  (cond
    (empty? l) nil
    (list? (first l)) (concat (atomi (first l)) (atomi (rest l)))
    :else (cons (first l) (atomi (rest l)))))

(atomi '())
(atomi '(zlatka darko (b a c) cvetko))

;; (cons '(1 2 3) '(4 5 6))
;; 
;; 4: izbrisi

(defn izbrisi [n l]
  (cond
    (empty? l) nil
    (list? (first l)) (cons (izbrisi n (first l)) (izbrisi n (rest l)))
    (not= (first l) n) (cons (first l) (izbrisi n (rest l)))
    :else (izbrisi n (rest l))))

(izbrisi 'a '())
(izbrisi 'a '(a b a))
(izbrisi 'a '(a (b a) b a))
(izbrisi 'a '(a ((a)) b a))

;; 5

(defn otstraniN
  ([n l] (otstraniN n l 1))
  ([n l counter]
   (cond
     (empty? l) nil
     (= counter n) (otstraniN n (rest l) (inc counter))
     (list? (first l)) (cons (otstraniN n (first l) 1) (otstraniN n (rest l) (inc counter)))
     :else (cons (first l) (otstraniN n (rest l) (inc counter))))))

(otstraniN 3 '((1 2 3 4) ((1 3 5) 3 1) (1 2 2 1)))

;; 6

(defn dodadi [a l]
  (cond
    (empty? l) nil
    :else (cons (cons a (first l)) (dodadi a (rest l)))))

(dodadi 'a '((1 2 3) (a b c)))
(dodadi 'a '())
(dodadi 'a '(() (1 2 3)))

;; 7

(defn koreni [a b c]
  (let [D (- (* b b) (* 4 a c))]
    (cond
      (> D 0) (conj [] (/ (+ (- 0 b) (Math/sqrt D)) (* 2 a)) (/ (- (- 0 b) (Math/sqrt D)) (* 2 a)))
      (= D 0) (conj [] (/ (- b) (* 2 a)))
      :else "Nema reshenie")))

(koreni 1 2 -3)
(koreni 1 2 1)

;; 8

(defn dodadi2 [a v]
  (cond
    (empty? v) []
    :else (conj (dodadi2 a (rest v)) (conj (first v) a))))


(dodadi2 'a '[[1 2 3] [a b c]])
(dodadi2 'a '[])
(dodadi2 'a '[[] [1 2 3]])
