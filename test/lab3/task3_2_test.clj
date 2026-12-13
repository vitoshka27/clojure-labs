(ns lab3.task3-2-test
  (:require [clojure.test :refer :all]
            [lab3.task3-2 :refer [pfilter-lazy]]))

(defn- measure-ms
  "Замер времени в мс"
  [f]
  (let [start (System/nanoTime)
        res (f)
        elapsed (/ (- (System/nanoTime) start) 1e6)]
    [res elapsed]))

(deftest test-pfilter-lazy
  (testing "1. Пустая коллекция"
    (is (empty? (pfilter-lazy even? '() 4 4)))
    (is (empty? (pfilter-lazy even? [] 4 4)))
    (is (empty? (pfilter-lazy even? nil 4 4))))

  (testing "2. Фильтрация конечной последовательности"
    (let [data (range 25)]
      (is (= (filter even? data) (pfilter-lazy even? data 4 3)))))

  (testing "3. Некратная длина, блок 1 и больше длины"
    (let [data (range 10)]
      (is (= (filter odd? data) (pfilter-lazy odd? data 3 2)))
      (is (= (filter odd? data) (pfilter-lazy odd? data 1 4)))
      (is (= (filter odd? data) (pfilter-lazy odd? data 100 4)))))

  (testing "4. Некорректные параметры"
    (is (empty? (pfilter-lazy even? (range 10) 0 4)))
    (is (empty? (pfilter-lazy even? (range 10) -2 4)))
    (is (empty? (pfilter-lazy even? (range 10) 4 0)))
    (is (empty? (pfilter-lazy even? (range 10) 4 -1))))

  (testing "5. Сохранение порядка при разной задержке"
    (let [pred (fn [x]
                 (Thread/sleep (if (< x 4) 30 5))
                 (even? x))
          data (range 8)]
      (is (= '(0 2 4 6) (pfilter-lazy pred data 2 4)))))

  (testing "6. Параметры по умолчанию"
    (let [data (range 15)]
      (is (= (filter even? data) (pfilter-lazy even? data)))
      (is (= (filter odd? data) (pfilter-lazy odd? data 3)))))

  (testing "7. Ленивость создания потока"
    (let [slow-pred (fn [x]
                      (Thread/sleep 300)
                      (even? x))
          [_ elapsed-ms] (measure-ms (fn [] (pfilter-lazy slow-pred (iterate inc 0) 4 4)))]
      (is (< elapsed-ms 50))))

  (testing "8. Бесконечные потоки (iterate и range)"
    (is (= '(0 2 4 6 8 10 12 14 16 18)
           (take 10 (pfilter-lazy even? (iterate inc 0) 4 4))))
    (is (= '(102 105 108 111 114)
           (take 5 (pfilter-lazy (fn [x] (and (> x 100) (= 0 (mod x 3))))
                                 (range)
                                 5
                                 4)))))

  (testing "9. Пропуск 5000 элементов в бесконечном потоке"
    (is (= '(5000 5001 5002 5003 5004)
           (take 5 (pfilter-lazy (fn [x] (>= x 5000)) (iterate inc 0) 10 4)))))

  (testing "10. Прирост скорости на бесконечном потоке"
    (let [heavy-even? (fn [x]
                        (Thread/sleep 25)
                        (even? x))
          [seq-res seq-ms] (measure-ms
                             (fn [] (doall (take 16 (filter heavy-even? (iterate inc 0))))))
          [par-res par-ms] (measure-ms
                             (fn [] (doall (take 16 (pfilter-lazy heavy-even? (iterate inc 0) 4 4)))))]
      (is (= seq-res par-res))
      (is (< par-ms (* 0.6 seq-ms))))))
