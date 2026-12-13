(ns lab1.task1-3)

(defn my-map
  "Аналог map для одного списка, выраженный через reduce"
  [f coll]
  (reduce (fn [acc x]
            (concat acc (list (f x))))
          '()
          coll))

(defn my-filter
  "Аналог filter, выраженный через reduce"
  [pred coll]
  (reduce (fn [acc x]
            (if (pred x)
              (concat acc (list x))
              acc))
          '()
          coll))

(defn- valid-chars
  "Фильтрует символы alphabet"
  [word alphabet]
  (my-filter (fn [ch]
               (or (empty? word)
                   (not= (str (last word)) (str ch))))
             alphabet))

(defn- extend-word
  "Расширяет одно слово всеми допустимыми символами через my-map"
  [word alphabet]
  (my-map (fn [ch] (str word ch))
          (valid-chars word alphabet)))

(defn- extend-words
  "Расширяет список слов всеми допустимыми продолжениями через reduce"
  [words alphabet]
  (reduce (fn [acc word]
            (concat acc (extend-word word alphabet)))
          '()
          words))

(defn generate-strings
  "Строки длины n без двух одинаковых символов подряд"
  [alphabet n]
  (cond
    (< n 0) '()
    (= n 0) '("")
    :else (reduce (fn [words _]
                    (extend-words words alphabet))
                  '("")
                  (range n))))

(defn -main
  "Демонстрация работы"
  [& _]
  (println (generate-strings [\a \b \c] 2))
  (println (generate-strings [\a \b] 3))
  (println (generate-strings [\a \b \c] 0))
  (println "n=5000 count:" (count (generate-strings [\a \b] 5000))))

(comment (-main))

