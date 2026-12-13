(ns lab3.task3-2)

(defn- split-blocks
  "Ленивое разбиение на блоки"
  [block-size coll]
  (lazy-seq
    (when (and (> block-size 0) (seq coll))
      (cons (take block-size coll)
            (split-blocks block-size (drop block-size coll))))))

(defn- concat-blocks
  "Ленивое объединение блоков"
  [blocks]
  (lazy-seq
    (when (seq blocks)
      (concat (first blocks)
              (concat-blocks (rest blocks))))))

(defn- process-batches
  "Обработка блоков пачками"
  [pred threads blocks]
  (lazy-seq
    (when (seq blocks)
      (let [batch (take threads blocks)
            rest-blocks (drop threads blocks)
            futures (doall (map (fn [block]
                                  (future (doall (filter pred block))))
                                batch))
            batch-results (concat-blocks (map deref futures))]
        (concat batch-results
                (process-batches pred threads rest-blocks))))))

(defn pfilter-lazy
  "Ленивый параллельный filter"
  ([pred coll] (pfilter-lazy pred coll 4 4))
  ([pred coll block-size] (pfilter-lazy pred coll block-size 4))
  ([pred coll block-size threads]
   (if (or (<= block-size 0) (<= threads 0))
     '()
     (process-batches pred threads (split-blocks block-size coll)))))

(defn -main
  "Демонстрация ускорения на бесконечном потоке"
  [& _]
  (let [heavy-even? (fn [n]
                      (Thread/sleep 20)
                      (even? n))]
    (println "Обычный filter:")
    (println (time (doall (take 20 (filter heavy-even? (iterate inc 0))))))
    (println "Ленивый параллельный pfilter-lazy:")
    (println (time (doall (take 20 (pfilter-lazy heavy-even? (iterate inc 0) 5 4)))))))

(comment (-main))
