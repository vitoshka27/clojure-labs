(ns lab3.task3-1)

(defn- split-blocks
  "Разбиение на блоки"
  [block-size coll]
  (when (and (> block-size 0) (seq coll))
    (lazy-seq
      (cons (take block-size coll)
            (split-blocks block-size (drop block-size coll))))))

(defn- concat-blocks
  "Объединение блоков"
  [blocks]
  (lazy-seq
    (when (seq blocks)
      (concat (first blocks)
              (concat-blocks (rest blocks))))))

(defn pfilter
  "Параллельный filter с блочной обработкой"
  ([pred coll] (pfilter pred coll 4))
  ([pred coll block-size]
   (if (or (empty? coll) (<= block-size 0))
     '()
     (->> (split-blocks block-size coll)
          (map (fn [block]
                 (future (doall (filter pred block)))))
          (doall)
          (map deref)
          (concat-blocks)
          (doall)))))

(defn -main
  "Демонстрация ускорения через time"
  [& _]
  (let [heavy-even? (fn [n]
                      (Thread/sleep 20)
                      (even? n))]
    (println "Обычный filter:")
    (println (time (doall (filter heavy-even? (range 40)))))
    (println "Параллельный pfilter:")
    (println (time (pfilter heavy-even? (range 40) 5)))))

(comment (-main))
