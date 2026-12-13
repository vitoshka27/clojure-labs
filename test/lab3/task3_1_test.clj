(ns lab3.task3-1-test
  (:require [clojure.test :refer :all]
            [lab3.task3-1 :refer [pfilter]]))

(defn- measure-ms
  "Замер времени в мс"
  [f]
  (let [start (System/nanoTime)
        res (f)
        elapsed (/ (- (System/nanoTime) start) 1e6)]
    [res elapsed]))

(deftest test-pfilter
  (testing "1. Пустая коллекция"
    (is (empty? (pfilter even? '() 4)))
    (is (empty? (pfilter even? [] 4)))
    (is (empty? (pfilter even? nil 4))))

  (testing "2. Фильтрация четных чисел"
    (let [data (range 20)]
      (is (= (filter even? data) (pfilter even? data 4)))))

  (testing "3. Длина не кратна размеру блока"
    (let [data (range 10)]
      (is (= (filter odd? data) (pfilter odd? data 3)))
      (is (= (filter odd? (range 7)) (pfilter odd? (range 7) 4)))))

  (testing "4. Размер блока 1 и больше длины"
    (let [data (range 10)]
      (is (= (filter even? data) (pfilter even? data 1)))
      (is (= (filter even? data) (pfilter even? data 100)))))

  (testing "5. Некорректный размер блока"
    (is (empty? (pfilter even? (range 10) 0)))
    (is (empty? (pfilter even? (range 10) -5))))

  (testing "6. Все отфильтрованы и все прошли"
    (is (empty? (pfilter even? [1 3 5 7 9] 2)))
    (is (= '(2 4 6 8) (pfilter even? [2 4 6 8] 2))))

  (testing "7. Сохранение порядка при разной задержке"
    (let [pred (fn [x]
                 (Thread/sleep (if (< x 4) 30 5))
                 (even? x))
          data (range 8)]
      (is (= '(0 2 4 6) (pfilter pred data 2)))))

  (testing "8. Размер блока по умолчанию"
    (let [data (range 15)]
      (is (= (filter (fn [x] (= 0 (mod x 3))) data)
             (pfilter (fn [x] (= 0 (mod x 3))) data)))))

  (testing "9. Большая коллекция (5000 элементов)"
    (let [data (range 5000)]
      (is (= (filter (fn [x] (= 0 (mod x 100))) data)
             (pfilter (fn [x] (= 0 (mod x 100))) data 50)))
      (is (empty? (pfilter (fn [_] false) data 50)))))

  (testing "10. Прирост скорости относительно filter"
    (let [heavy-even? (fn [x]
                        (Thread/sleep 25)
                        (even? x))
          data (range 16)
          [seq-res seq-ms] (measure-ms (fn [] (doall (filter heavy-even? data))))
          [par-res par-ms] (measure-ms (fn [] (pfilter heavy-even? data 4)))]
      (is (= seq-res par-res))
      (is (< par-ms (* 0.6 seq-ms))))))
