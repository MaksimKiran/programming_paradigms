;; Аудиториски вежби број 4
;; Рекурзија 2. Секвенци

(conj '(5 7 6) 10)
(conj '[2 3 4] 10)
(conj '[1 2 3] '[1 2 3])

;; Задачи за посложена рекурзија и секвенци
;; 1. Дефинирај функција brpodlisti со еден аргумент – листа, која го враќа бројот на подлисти
;; на кое било ниво во листата.
;; Пример:
;; > (brpodlisti '((a) 3 4)) --> 1
;; > (brpodlisti '(a (3) (4))) --> 2
;; > (brpodlisti '(a (3 (4))) --> 2
;; > (brpodlisti '()) --> 0


(defn brpodlisti [l]
  (cond
    (empty? l) 0
    (list? (first l)) (+ 1 (brpodlisti (first l)) (brpodlisti (rest l)))
    :else (brpodlisti (rest l))))

(brpodlisti '((a) 3 4))
(brpodlisti '(a (3) (4)))
(brpodlisti '(a (3 (4))))
(brpodlisti '())

;; 2. Дефинирај функција broevi која работи со аргумент – листа, и враќа листа од броеви кои се
;; содржат во листата на кое било ниво.
;; Пример:
;; > (broevi '(a b c)) --> nil
;; > (broevi '()) --> nil
;; > (broevi '(3 (1 2) 4 c)) --> (3 1 2 4)

(defn broevi [l]
  (cond
    (empty? l) nil
    (number? (first l)) (cons (first l) (broevi (rest l)))
    (list? (first l)) (concat (broevi (first l)) (broevi (rest l)))
    :else (broevi (rest l))))

(broevi '(a b c))
(broevi '())
(broevi '(3 (1 2) 4 c))
(broevi '(3 (1 (4 (5 6))) a b))
;; 
;; 3. Дефинирај функција atomi која работи со еден аргумент – листа и враќа листа од сите
;; атоми преместени на прво ниво.
;; Пример:
;; > (atomi '()) --> nil
;; > (atomi '(zlatka darko (b a c) cvetko)) --> (zlatka darko b a c cvetko)
;; > (atomi '(a b (a (b c)))) --> (a b a b c)
;; 

(defn atomi [l]
  (cond
    (empty? l) nil
    (list? (first l)) (concat (atomi (first l)) (atomi (rest l)))
    :else (cons (first l) (atomi (rest l)))))

(atomi '())
(atomi '(zlatka darko (b a c) cvetko))
(atomi '(a b (a (b c))))
(atomi '(a 2 (a (7 c))))


;; 4. Дефинирај функција izbrisi која даден аргумент го брише од сите нивоа на дадена листа.
;; Пример:
;; > (izbrisi 'a '()) --> nil
;; > (izbrisi 'a '(a b a)) --> (b)
;; > (izbrisi 'a '(a (b a) b a)) --> ((b) b)
;; > (izbrisi 'a '(a ((a)) b a)) --> ((nil) b)

(defn izbrisi [a l]
  (cond
    (empty? l) nil
    (list? (first l)) (cons (izbrisi a (first l)) (izbrisi a (rest l)))
    (not= (first l) a) (cons (first l) (izbrisi a (rest l)))
    :else (izbrisi a (rest l))))

(izbrisi 'a '())
(izbrisi 'a '(a b a))
(izbrisi 'a '(a (b a) b a))
(izbrisi 'a '(a ((a)) b a))

;; 5. Дефинирај функција otstraniN, која прима два аргументи: природен број n и листа, и ја
;; враќа листата која се добива со отстранување на n-от елемент од секоја подлиста (на сите
;; нивоа) од оригиналната листа.
;; Пример:
;; > (otstraniN 3 '((1 2 3 4)((1 3 5) 3 1)(1 2 2 1))) --> ((1 2 4)((1 3) 3))
(defn otstraniN
  ([n l] (otstraniN n l 1))
  ([n l counter]
   (cond
     (empty? l) ()
     (= counter n) (otstraniN n (rest l) (+ 1 counter))
     (list? (first l)) (cons (otstraniN n (first l) 1) (otstraniN n (rest l) (+ 1 counter)))
     :else (cons (first l) (otstraniN n (rest l) (+ 1 counter))))))

(otstraniN 3 '((1 2 3 4) ((1 3 5) 3 1) (1 2 2 1)))

;; 
;; 6. Дефинирај функција dodadi која работи со два аргументи, атом и листа од листи.
;; Функцијата треба да го додаде атомот на секоја од листите.
;; Пример:
;; > (dodadi 'a '((1 2 3) (a b c))) --> ((a 1 2 3) (a a b c))
;; > (dodadi 'a '()) --> nil
;; > (dodadi 'a '(() (1 2 3))) --> ((a) (a 1 2 3))
;; 

(defn dodadi [a l]
  (cond
    (empty? l) nil
    :else (cons (cons a (first l)) (dodadi a (rest l)))))

(cons 'a nil)
(conj [] 'a [])
;; (conj 'a []) 
;; 
(dodadi 'a '((1 2 3) (a b c)))
(dodadi 'a '())
(dodadi 'a '(() (1 2 3)))
;; 
;; 7. Дефинирај функција koreni која за дадени три реални броја a, b и c, враќа вектор составен
;; од корените на квадратната равенка ax2 + bx + c = 0, доколку такви постојат. Ако не постојат,
;; функцијата го враќа стрингот “Nema reshenie”.
;; Пример:
;; > (koreni 1 2 -3) --> [1.0 -3.0]
;; > (koreni 1 2 1) --> [-1]
;; > (koreni 1 1 1) --> “Nema reshenie”

(defn koreni [a b c]
  (let [D (- (* b b) (* 4 a c))]
    (cond
      (> D 0) (conj [] (/ (+ (- 0 b) (Math/sqrt D)) (* 2 a)) (/ (- (- 0 b) (Math/sqrt D)) (* 2 a)))
      (= D 0) (conj [] (/ (- b) (* 2 a)))
      :else "Nema reshenie")))

(defn koreni1 [a b c]
  (let [D (- (* b b) (* 4 a c))]
    (cond
      (> D 0) (conj [] (/ (+ (- 0 b) (Math/sqrt D)) (* 2 a)) (/ (- (- 0 b) (Math/sqrt D)) (* 2 a)))
      (= D 0) (conj [] (/ (- 0 b) (* 2 a)))
      :else "Nema reshenie")))

(koreni 1 2 -3)
(koreni1 1 2 -3)

;; 8. Модифицирај ја функцијата dodadi од задача 6, така што таа ќе работи со два аргументи,
;; атом и вектор од вектори. Функцијата овој пат треба да го додаде атомот на секој од
;; векторите.
;; Пример:
;; > (dodadi 'a '[[1 2 3] [a b c]]) --> [[a b c a][1 2 3 a]]
;; > (dodadi 'a '[]) --> []
;; > (dodadi 'a '[[] [1 2 3]]) --> [[1 2 3 a][a]]


(defn dodadi_v [a v]
  (cond
    (empty? v) []
    :else (conj (dodadi_v a (rest v)) (conj (first v) a))))


(dodadi_v 'a '[[1 2 3] [a b c]])
(dodadi_v 'a '[])
(dodadi_v 'a '[[] [1 2 3]])

;; IMPORTANT:
;; (cons element 'sequence), the element is first
;; (conj 'sequence element), and the implementation differs depending on the sequence type:
;; (conj vector element) adds the element to the end of the vector
;; (conj sequence element) adds the element to the beggining of the vector
;; conj always performs the cheapest insertion method depending on sequence (cheapest for sequence is at beggining, cheapest for vector is at the end)