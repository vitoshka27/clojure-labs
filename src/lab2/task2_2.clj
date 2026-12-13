(ns lab2.task2-2)

(defn- trap-step
  "Площадь одной трапеции на отрезке [t1, t2]."
  [f t1 t2]
  (* 0.5 (- t2 t1) (+ (f t1) (f t2))))

(defn integrate-stream
  "Численное интегрирование с бесконечным потоком частичных решений."
  ([f] (integrate-stream f 0.1))
  ([f step-size]
   (let [h (double step-size)
         next-step (fn [[t cur-sum]]
                     (let [next-t (+ t h)
                           trap (* 0.5 h (+ (f t) (f next-t)))]
                       [next-t (+ cur-sum trap)]))
         stream (map second (iterate next-step [0.0 0.0]))]
     (fn [x]
       (let [x (double x)
             sign (if (< x 0.0) -1.0 1.0)
             abs-x (Math/abs x)
             k (int (Math/floor (/ abs-x h)))
             base-val (nth stream k)
             tail-len (- abs-x (* k h))
             tail-val (if (> tail-len 1e-12)
                        (trap-step f (* k h) abs-x)
                        0.0)]
         (* sign (+ base-val tail-val)))))))

(comment
  (def int-cos (integrate-stream (fn [t] (Math/cos t)) 0.05))
  (int-cos 0.0)
  (int-cos (/ Math/PI 2))
  (int-cos Math/PI))
