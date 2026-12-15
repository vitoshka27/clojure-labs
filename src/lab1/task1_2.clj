(ns lab1.task1-2)

(defn- extend-word
  "Расширяет слово символами алфавита"
  [prefix alphabet]
  (loop [alphabet alphabet
         acc '()]
    (if (empty? alphabet)
      acc
      (let [ch (first alphabet)
            next-acc (if (and (seq prefix) (= (str (last prefix)) (str ch)))
                       acc
                       (cons (str prefix ch) acc))]
        (recur (rest alphabet) next-acc)))))

(defn- extend-words
  "Расширяет список слов алфавитом"
  ([words alphabet]
   (extend-words words alphabet '()))
  ([words alphabet acc]
   (if (empty? words)
     acc
     (let [word (first words)
           word-extensions (extend-word word alphabet)]
       (recur (rest words) alphabet (concat word-extensions acc))))))

(defn generate-strings
  "Строки длины n без двух одинаковых символов подряд"
  [alphabet n]
  (cond
    (< n 0) '()
    (= n 0) '("")
    :else
    (loop [step n
           words '("")]
      (if (= step 0)
        words
        (recur (dec step) (extend-words words alphabet))))))

(defn -main
  "Демонстрация"
  [& _]
  (println (generate-strings [\a \b \c] 2))
  (println (generate-strings [\a \b] 3))
  (println (generate-strings [\a \b \c] 0))
  (println "n=5000 count:" (count (generate-strings [\a \b] 5000))))

(comment (-main))
