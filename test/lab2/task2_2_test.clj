(ns lab2.task2-2-test
  (:require [clojure.test :refer :all]
            [lab2.task2-1 :as t2-1]
            [lab2.task2-2 :refer [integrate-stream]]))

(def eps 1e-3)

(defn- approx=
  "Сравнение с погрешностью"
  ([expected actual] (approx= expected actual eps))
  ([expected actual tol]
   (< (Math/abs (- (double expected) (double actual))) tol)))

(deftest test-integrate-stream
  (testing "1. Нулевой предел: интеграл от 0 до 0 равен 0"
    (is (approx= 0.0 ((integrate-stream (fn [_] 5.0) 0.05) 0.0) 1e-12))
    (is (approx= 0.0 ((integrate-stream (fn [t] (Math/cos t)) 0.05) 0.0) 1e-12))
    (is (approx= 0.0 ((integrate-stream (fn [t] (* 2.0 t)) 0.05) -0.0) 1e-12)))

  (testing "2. Интеграл от константы: f(t) = 5"
    (let [f-int (integrate-stream (fn [_] 5.0) 0.05)]
      (is (approx= 0.1 (f-int 0.02) 1e-9))
      (is (approx= 10.0 (f-int 2.0) 1e-9))
      (is (approx= 11.85 (f-int 2.37) 1e-9))))

  (testing "3. Интеграл от линейной функции: f(t) = 2*t (первообразная x^2)"
    (let [f-int (integrate-stream (fn [t] (* 2.0 t)) 0.05)]
      (is (approx= 0.0009 (f-int 0.03) 1e-9))
      (is (approx= 2.25 (f-int 1.5) 1e-9))
      (is (approx= 9.0 (f-int 3.0) 1e-9))
      (is (approx= (* 4.17 4.17) (f-int 4.17) 1e-9))))

  (testing "4. Нелинейная функция f(t) = 3*t^2 и рост точности при уменьшении шага"
    (let [f (fn [t] (* 3.0 t t))
          coarse (integrate-stream f 0.2)
          fine (integrate-stream f 0.01)
          exact 8.0
          err-coarse (Math/abs (- exact (coarse 2.0)))
          err-fine (Math/abs (- exact (fine 2.0)))]
      (is (approx= exact (fine 2.0)))
      (is (< err-fine err-coarse))))

  (testing "5. Интеграл от cos(t) (первообразная sin(x))"
    (let [f-int (integrate-stream (fn [t] (Math/cos t)) 0.01)]
      (is (approx= 1.0 (f-int (/ Math/PI 2))))
      (is (approx= 0.0 (f-int Math/PI)))
      (is (approx= -1.0 (f-int (* 1.5 Math/PI))))
      (is (approx= 0.0 (f-int (* 2.0 Math/PI))))))

  (testing "6. Отрицательный верхний предел"
    (let [const-int (integrate-stream (fn [_] 5.0) 0.05)
          lin-int (integrate-stream (fn [t] (* 2.0 t)) 0.05)
          cos-int (integrate-stream (fn [t] (Math/cos t)) 0.01)]
      (is (approx= -10.0 (const-int -2.0) 1e-9))
      (is (approx= -2.25 (lin-int -1.5) 1e-9))
      (is (approx= -1.0 (cos-int (- (/ Math/PI 2)))))
      (is (approx= 0.0 (cos-int (- Math/PI))))))

  (testing "7. Шаг по умолчанию (вызов с одним аргументом)"
    (let [f-int (integrate-stream (fn [t] (* 2.0 t)))]
      (is (approx= 4.0 (f-int 2.0) 1e-9))
      (is (approx= 6.25 (f-int 2.5) 1e-9))))

  (testing "8. Независимость разных первообразных"
    (let [f1-int (integrate-stream (fn [_] 5.0) 0.05)
          f2-int (integrate-stream (fn [t] (* 2.0 t)) 0.1)]
      (is (approx= 10.0 (f1-int 2.0) 1e-9))
      (is (approx= 4.0 (f2-int 2.0) 1e-9))
      (is (approx= 15.0 (f1-int 3.0) 1e-9))
      (is (approx= 9.0 (f2-int 3.0) 1e-9))))

  (testing "9. Кэширование потока при построении графика (повторные, пройденные и новые точки)"
    (let [counter (atom 0)
          f (fn [t]
              (swap! counter inc)
              (* 2.0 t))
          f-int (integrate-stream f 0.05)]
      (f-int 5.0)
      (let [calls-after-first @counter]
        (is (> calls-after-first 0))
        (f-int 5.0)
        (is (= calls-after-first @counter))
        (f-int 2.0)
        (is (= calls-after-first @counter))
        (f-int 5.05)
        (is (= (+ calls-after-first 2) @counter)))))

  (testing "10. Длинная сетка без переполнения стека (5000 шагов)"
    (let [lin-int (integrate-stream (fn [t] (* 2.0 t)) 0.01)
          cos-int (integrate-stream (fn [t] (Math/cos t)) 0.01)]
      (is (approx= 2500.0 (lin-int 50.0) 1e-6))
      (is (approx= (Math/sin 50.0) (cos-int 50.0)))))

  (testing "11. Согласованность результатов 2.1 и 2.2 на одинаковых точках"
    (let [f (fn [t] (Math/cos t))
          m-int (t2-1/integrate-memo f 0.05)
          s-int (integrate-stream f 0.05)]
      (doseq [x [-3.14 -1.23 0.0 0.02 1.57 4.33]]
        (is (approx= (m-int x) (s-int x) 1e-12))))))
