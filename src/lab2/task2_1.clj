(ns lab2.task2-1)

(defn- trap-step
  "Площадь одной трапеции"
  [f t1 t2]
  (* 0.5 (- t2 t1) (+ (f t1) (f t2))))

(defn integrate-memo
  "Численное интегрирование методом трапеций с мемоизацией"
  ([f] (integrate-memo f 0.1))
  ([f step-size]
   (let [h (double step-size)
         mem-step (memoize
                   (fn [self k]
                     (if (<= k 0)
                       0.0
                       (+ (self self (dec k))
                          (trap-step f (* (dec k) h) (* k h))))))]
     (fn [x]
       (let [x (double x)
             sign (if (< x 0.0) -1.0 1.0)
             abs-x (Math/abs x)
             k (int (Math/floor (/ abs-x h)))]
         (loop [i 0]
           (when (<= i k)
             (mem-step mem-step i)
             (recur (inc i))))
         (let [base-val (mem-step mem-step k)
               tail-len (- abs-x (* k h))
               tail-val (if (> tail-len 1e-12)
                          (trap-step f (* k h) abs-x)
                          0.0)]
           (* sign (+ base-val tail-val))))))))

(defn -main
  "Демонстрация и замер времени"
  [& _]
  (let [int-cos (integrate-memo (fn [t] (Math/cos t)) 0.01)]
    (println "0:" (int-cos 0.0))
    (println "pi/2:" (int-cos (/ Math/PI 2)))
    (println "pi:" (int-cos Math/PI))
    (println "Первый вызов x=50:")
    (println (time (int-cos 50.0)))
    (println "Повторный вызов x=50:")
    (println (time (int-cos 50.0)))))

(comment (-main))
