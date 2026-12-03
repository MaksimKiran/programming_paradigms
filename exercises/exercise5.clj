;; Аудиториски вежби број 5
;; Секвенци. Мрзливи секвенци и list
;; comprehension

(seq [1 2 3])
(into [] (filter even? [1 2 3 4]))
(into #{} [1 2 2 3])

(conj [1 2 3 4] 5)
(conj '(1 2 3 4) 5)
(conj '(1 2 3) 4 5)

(coll? [1 2])
(seq? [1 2])
(seq? (seq [1 2]))
(list? '(1 2))
(map? {:a 1})
(set? #{1 2})


;; contains raboti so kluchevi. Kaj vektorite, kluchevite se indeksite

(contains? {:a 1 :b 2} :a)
(contains? [1 2 3 4] 0)
(contains? [1 2 3 4] 4)

(distinct? '(1 2 2))
(distinct? 1 2 3)

(empty? [])
(every? even? [2 4 6])
(not-every? even? [2 4 5])
(not-any? neg? [1 2 3])
(some neg? [1 -2 3])
(some even? [1 3 5])

(take 20 (iterate inc 1))
;; first 20 numbers powers of 2
(take 20 (iterate (fn [x] (* 2 x)) 1))

;; first 20 numbers divisible by 17
(take 20 (iterate (fn [x] (+ 17 x)) 0))

;; Fibonacci

(defn next-pair [pair]
  [(second pair) (+ (first pair) (second pair))])

(next-pair [3 5])
(take 10 (iterate next-pair [0 1]))

(map second (take 10 (iterate next-pair [0 1])))


;; Prime numbers

(defn divides [d n] (integer? (/ n d)))
(divides 2 4)

(defn prime [n]
  (not-any? (fn [d] (divides d n)) (range 2 (inc (Math/sqrt n)))))

(prime 2)
(prime 3)
(prime 4)
(prime 5)

;; first 20 prime numbers

(take 20 (filter prime (iterate inc 2)))

(defn hypotenuse [a b]
  (let [a2 (* a a) b2 (* b b)] (Math/sqrt (+ a2 b2))))

(hypotenuse 3 4)

(for [x (range 1 11)] (* x x))
(take 10 (for [x (iterate inc 1)] (* x x)))

(for [x (range 1 11) :when (even? x)] (* x x))

(for [x "abc" y '(1 2)] [x y])


;; when i while

(for [x (range 3) y (range 3) :when (not= x y)] [x y])
(for [x (range 3) y (range 3) :while (not= x y)] [x y])

(for [x (range 1 6) :let [y (* x x) z (* x x x)]] (list x y z))

;; partial functions

(def hundred-times (partial * 100))
(hundred-times 5)

(defn member [e coll] (some (partial = e) coll))
(member 5 [1 2 3 4 5])

((partial = 'e) 'b)

(defn zip [a b]
  (for [x a :while (not (empty? a)) y b :while (not (empty? b))] [x y]))

(zip '(1 2 3) '(a b c))
(zip '(1 2 3) '())

;; Zadachi:

;; 1. (Задача 8 од аудиториски вежби 4) Модифицирај ја функцијата dodadi од задача 6
;; (аудиториски вежби 4), така што таа ќе работи со два аргументи, атом и вектор од вектори.
;; Функцијата овој пат треба да го додаде атомот на секој од векторите.
;; Пример:
;; > (dodadi 'a '[[1 2 3] [a b c]]) --> [[a b c a] [1 2 3 a]]
;; > (dodadi 'a '[]) --> []
;; > (dodadi 'a '[[] [1 2 3]]) --> [[1 2 3 a] [a]]


(defn dodadi [a v]
  (into [] (for [x v] (conj x a))))

(dodadi "makso" [[1 2 3] [4 5 6] []])

;; 2. Дефинирај функција geom која за дадени a, q и n враќа секвенца од првите n членови на
;; геометриската прогресија со прв член a и количник q. Да се користи функцијата iterate.
;; Пример:
;; > (geom 3 2 5) --> (3 6 12 24 48)
;; > (geom 1 10 4) --> (1 10 100 1000)
;; > (geom 5 2 0) --> ()

(defn geom [a q n]
  (take n (iterate (fn [x] (* x q)) a)))

(defn geom2 [a q n]
  (take n (iterate (partial * q) a)))

(geom 3 2 5)
(geom2 1 10 4)
;; 
;; 3. Користејќи ја функцијата collatz-1 од Пример 1, дефинирај функција collatz-cekori која за
;; даден природен број n враќа колку чекори се потребни низата на Колац да стигне до 1. Да се
;; користат iterate и for со модификаторот :while.
;; Пример:
;; > (collatz-cekori 7) --> 16
;; > (collatz-cekori 8) --> 3
;; > (collatz-cekori 1) --> 0
;; > (collatz-cekori 27) --> 111

;; primer 1: Collatz

(defn collatz-1 [n]
  (cond
    (even? n) (/ n 2)
    (odd? n) (inc (* 3 n))))

(take 15 (iterate collatz-1 40))

(defn collatz-cekori [n]
  (count (for [x (iterate collatz-1 n) :while (not= x 1)] x)))

(collatz-cekori 8)
(collatz-cekori 7)

;; 4. Дефинирај функција pitagorini која за даден природен број n ги враќа сите Питагорини
;; тројки [a b c], каде a < b < c ≤ n и a² + b² = c².
;; Пример:
;; > (pitagorini 15) --> ([3 4 5] [5 12 13] [6 8 10] [9 12 15])
;; > (pitagorini 4) --> ()


(defn pitagorini [n]
  (for [x (range 1 (inc n))
        y (range (inc x) (inc n))
        z (range (inc y) (inc n))
        :when (= (+ (* x x) (* y y)) (* z z))]
    (seq [x y z])))

(pitagorini 15)


;; 5. Дефинирај функција tablica која за даден природен број n враќа секвенца од тројки [x y
;; x·y] за сите x, y од 1 до n (таблица множење). Потоа дефинирај функција tablica-neparni која
;; ги враќа само тројките каде производот е непарен. Да се користат модификаторите :let и
;; :when.
;; Пример:
;; > (tablica 2) --> ([1 1 1] [1 2 2] [2 1 2] [2 2 4])
;; > (tablica-neparni 3) --> ([1 1 1] [1 3 3] [3 1 3] [3 3 9])

(defn tablica [n]
  (for [x (range 1 (inc n)) y (range 1 (inc n))] [x y (* x y)]))

(tablica 2)
(tablica 3)

(defn tablica-neparni [n]
  (let [v (tablica n)]
    (for [p v :when (odd? (nth p 2))] p)))

(defn tablica-neparni2 [n]
  (for [x (range 1 (inc n))
        y (range 1 (inc n))
        :let [p (* x y)]
        :when (odd? p)]
    [x y p]))

(tablica-neparni 3)
(tablica-neparni2 3)

;; 6. Дефинирај функција deliteli која ги враќа сите вистински делители на природниот број n
;; (делителите помали од n), и функција sovrsen? која проверува дали n е совршен број (број еднаков на збирот на своите вистински делители) . Потоа, со помош на filter и iterate, најди ги
;; првите три совршени броја. Да се искористи функцијата divides од Пример 3.

(defn deliteli [n]
  (for [d (range 1 n) :when (divides d n)] d))

(deliteli 6)

(defn sovrsen? [n]
  (let [s (apply + (deliteli n))]
    (= s n)))

(sovrsen? 6)
(sovrsen? 5)

(take 3 (filter sovrsen? (iterate inc 1)))

;; 7. Дефинирај функција podmnozestvo? која за две колекции a и b проверува дали секој
;; елемент од a е содржан и во b. Да се користат every?, some и partial.
;; Пример:
;; > (podmnozestvo? '(1 2) '(3 2 1)) --> true
;; > (podmnozestvo? [1 4] [3 2 1]) --> false
;; > (podmnozestvo? [] [1 2]) --> true
;; > (podmnozestvo? "ab" "abc") --> true

(defn member? [e coll] (some (partial = e) coll))
(member? 2 [1 2 3])

(defn podmnozestvo? [a b]
  (every? (fn [e] (member? e b)) a))

(podmnozestvo? '(1 2) '(3 2 1))
(podmnozestvo? [1 4] [3 2 1])
(podmnozestvo? [] [1 2])
(podmnozestvo? "ab" "abc")

;; 8. Дефинирај функција tipovi која прима колекција и враќа мапа со бројот на листи, вектори,
;; мапи и множества кои се наоѓаат во неа (на прво ниво).
;; Пример:
;; > (tipovi ['(1 2) [3] {:a 1} #{4} [5 6] 7])
;; --> {:listi 1, :vektori 2, :mapi 1, :mnozestva 1}
;; > (tipovi []) --> {:listi 0, :vektori 0, :mapi 0, :mnozestva 0}
;; 


(defn tipovi [coll]
  {:listi (count (filter list? coll))
   :vektori (count (filter vector? coll))
   :mapi (count (filter map? coll))
   :mnozestva (count (filter set? coll))})

(tipovi ['(1 2) [3] {:a 1} #{4} [5 6] 7])

;; 9. Дефинирај функција prosti-parovi која за даден природен број n ги враќа сите парови [x y],
;; каде 1 ≤ x < y ≤ n, за кои збирот x + y е прост број. Да се искористи функцијата prime од
;; Пример 3.
;; Пример:
;; > (prosti-parovi 5) --> ([1 2] [1 4] [2 3] [2 5] [3 4])
;; > (prosti-parovi 3) --> ([1 2] [2 3])

(defn prosti-parovi [n]
  (for [x (range 1 (inc n)) y (range (inc x) n) :when (prime (+ x y))] [x y]))

(prosti-parovi 5)




