(ns lab2.task2-2-test
  (:require [clojure.test :refer :all]
            [lab2.task2-2 :refer [integrate-stream]]))

(def eps 1e-3)

(defn- approx=
  "Проверяет равенство двух чисел с точностью eps."
  [expected actual]
  (< (Math/abs (- (double expected) (double actual))) eps))

(deftest test-integrate-stream
  (testing "1. Интеграл от константы: f(t) = 5. Интеграл от 0 до x равен 5*x"
    (let [f (fn [_] 5.0)
          f-int (integrate-stream f 0.05)]
      (is (approx= 0.0 (f-int 0.0)))
      (is (approx= 10.0 (f-int 2.0)))
      (is (approx= 11.85 (f-int 2.37)))))

  (testing "2. Интеграл от линейной функции: f(t) = 2*t. Первообразная x^2"
    (let [f (fn [t] (* 2.0 t))
          f-int (integrate-stream f 0.05)]
      (is (approx= 0.0 (f-int 0.0)))
      (is (approx= 9.0 (f-int 3.0)))
      (is (approx= 2.25 (f-int 1.5)))))

  (testing "3. Интеграл от cos(t): первообразная sin(x)"
    (let [f (fn [t] (Math/cos t))
          f-int (integrate-stream f 0.01)]
      (is (approx= 0.0 (f-int 0.0)))
      (is (approx= 1.0 (f-int (/ Math/PI 2))))
      (is (approx= 0.0 (f-int Math/PI)))))

  (testing "4. Отрицательный верхний предел для cos(t)"
    (let [f (fn [t] (Math/cos t))
          f-int (integrate-stream f 0.01)]
      (is (approx= -1.0 (f-int (- (/ Math/PI 2)))))))

  (testing "5. Проверка оптимизации потоком: повторный вызов не пересчитывает f"
    (let [counter (atom 0)
          f (fn [t]
              (swap! counter inc)
              (* 2.0 t))
          f-int (integrate-stream f 0.05)]
      ;; Первый проход: вычисляет шаги до x = 5.0 и запоминает в звеньях потока
      (f-int 5.0)
      (let [calls-after-first @counter]
        (is (> calls-after-first 0))
        ;; Повторный вызов: поток уже реализован, вызовов f больше нет
        (f-int 5.0)
        (is (= calls-after-first @counter))))))
