(ns lab1.task1-1)

(defn- extend-word
  "Расширение слова символами алфавита"
  [prefix alphabet]
  (if (empty? alphabet)
    '()
    (let [ch (first alphabet)
          tail (extend-word prefix (rest alphabet))]
      (if (and (seq prefix) (= (str (last prefix)) (str ch)))
        tail
        (cons (str prefix ch) tail)))))

(defn- extend-words
  "Расширнение списка слов"
  [words alphabet]
  (if (empty? words)
    '()
    (concat (extend-word (first words) alphabet)
            (extend-words (rest words) alphabet))))

(defn generate-strings
  "Строки длины n без двух одинаковых символов подряд"
  [alphabet n]
  (cond
    (< n 0) '()
    (= n 0) '("")
    :else (extend-words (generate-strings alphabet (dec n)) alphabet)))

(defn -main
  "Демонстрация работы"
  [& _]
  (println (generate-strings [\a \b \c] 2))
  (println (generate-strings [\a \b] 3))
  (println (generate-strings [\a \b \c] 0)))

(comment (-main))
