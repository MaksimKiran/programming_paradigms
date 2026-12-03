;; Лаб 2 
;; 
;; Дефинирајте рекурзивна функција brlisti со еден аргумент листа која го враќа бројот на вгнездени листи (на прво ниво) во дадената листа,
;; користејќи го предикатот list?.
;; 
;; Примери:
;; (brlisti '(a (b c) (d) e)) --> 2
;; (brlisti '(a b c)) --> 0
;; (brlisti '((1 (2)) 3)) --> 1
;; (brlisti '()) --> 0

(defn brlisti [l]
  (cond
    (empty? l) 0
    (list? (first l)) (+ 1 (brlisti (rest l)))
    :else (brlisti (rest l))))

(brlisti '(a (b c) (d) e))
(brlisti '(a b c))
(brlisti '((1 (2)) 3))
(brlisti '())

;; Дефинирајте рекурзивна функција suma_osnova која за дадени два ненегативни цели броеви m и n ја враќа следната сума според формулата:
;; 
;; S(m, n) = n1 + n2 + n3 + ... + nm (за m = 0 резултатот е 0)
;; 
;; Да се користи експлицитен пренос на состојба (опашеста рекурзија), 
;; вклучувајќи и помошна рекурзивна функција за пресметување на степен (без користење на Math/pow).
;;
;; Примери:
;; (suma_osnova 3 2) --> 14
;; (suma_osnova 4 3) --> 120
;; (suma_osnova 0 5) --> 0


(defn stepen
  ([m n] (stepen m n 1))
  ([m n counter]
   (cond
     (= counter n) m
     :else (* m (stepen m n (inc counter))))))

(stepen 2 2)
(stepen 2 3)

;; we need n^1 + n^2 + ... + n^m

(defn suma_osnova
  ([m n] (suma_osnova m n 1))
  ([m n exponent]
   (cond
     (= exponent m) (stepen n m)
     :else (+ (stepen n exponent) (suma_osnova m n (inc exponent))))))


(suma_osnova 3 2)
(suma_osnova 4 3)

;; Дефинирајте рекурзивна функција delivi_so со два аргументи [n l],
;; која за даден цел број n (n != 0) и листа од цели броеви l враќа
;; нова листа составена само од оние броеви од l кои се деливи со n 
;; без остаток, т.е. за кои важи (== (rem x n) 0) (во истиот редослед).
;; Ако нема такви броеви или листата е празна, функцијата враќа nil.
;; ;; 
;; Примери:
;; (delivi_so 3 '(1 3 5 6 9 -4 -12)) --> (3 6 9 -12)
;; (delivi_so 5 '(1 2 3)) --> nil
;; (delivi_so 2 '()) --> nil

(defn delivi_so [n l]
  (cond
    (empty? l) nil
    (integer? (/ (first l) n)) (cons (first l) (delivi_so  n (rest l)))
    :else (delivi_so n (rest l))))

(delivi_so 3 '(1 3 5 6 9 -4 -12))
(delivi_so 5 '(1 2 3))
(delivi_so 2 '())

;; verzija so for ciklus

(defn for_delivi_so [n l]
  (for [x l :when (integer? (/ x n))] x))

(for_delivi_so 3 '(1 3 5 6 9 -4 -12))
(for_delivi_so 5 '(1 2 3))
(for_delivi_so 2 '())

;; Дефинирајте рекурзивна функција – предикат sovrsen која за даден природен број n проверува дали е совршен број (враќа true или false).
;; 
;; Еден природен број n е совршен ако е еднаков на збирот на сите негови вистински делители (1 <= d < n)
;; за кои важи (== (rem n d) 0), т.е. n = d1 + d2 + ... + dk.
;; 
;; Примери:
;; (sovrsen 6) --> true (бидејќи 1 + 2 + 3 = 6)
;; (sovrsen 28) --> true
;; (sovrsen 10) --> false

(defn sovrsen?
  ([n] (sovrsen? 1 n 0))
  ([index n sum]
   (cond
     (= index n) (= sum n)
     (integer? (/ n index)) (sovrsen? (inc index) n (+ sum index))
     :else (sovrsen? (inc index) n sum))))

(sovrsen? 6)
(sovrsen? 10)
(sovrsen? 28)

(take 3 (filter sovrsen? (iterate inc 1)))

;; Дефинирајте рекурзивна функција kvadriraj со еден аргумент – листа, 
;; која враќа нова листа од броеви што ги содржи квадратите
;; на сите броеви од оригиналната листа (на прво ниво),
;; а како последен елемент на листата го додава вкупниот број на обработени броеви.
;; Елементите кои не се броеви треба да се игнорираат.
;; 
;; Формула: за секој број x се пресметува x' = x2.
;; 
;; Примери:
;; (kvadriraj '(2 3 4)) --> (4 9 16 3)
;; (kvadriraj '(5 x (1 2))) --> (25 1)
;; (kvadriraj '()) --> (0)

(defn kvadriraj
  ([l] (kvadriraj l 0))
  ([l counter]
   (cond
     (empty? l) (list counter)
     (number? (first l)) (cons (* (first l) (first l)) (kvadriraj (rest l) (inc counter)))
     :else (kvadriraj (rest l) counter))))

(kvadriraj '(2 3 4))


