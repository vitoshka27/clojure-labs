(ns lab1.task1-4-test
  (:require [clojure.test :refer :all]
            [lab1.task1-4 :refer [generate-strings]]))

(deftest test-generate-strings
  (testing "1. n = 0 (одна пустая строка)"
    (is (= [""] (generate-strings [\a \b] 0))))

  (testing "2. n = 1 (строки из одного символа)"
    (is (= #{"a" "b"} (set (generate-strings [\a \b] 1)))))

  (testing "3. n = 2, алфавит a, b, c"
    (let [res (generate-strings [\a \b \c] 2)
          expected #{"ab" "ac" "ba" "bc" "ca" "cb"}]
      (is (= expected (set res)))
      (is (= 6 (count res)))))

  (testing "4. n = 3: алфавит из 2 символов"
    (let [res (generate-strings [\a \b] 3)
          expected #{"aba" "bab"}]
      (is (= expected (set res)))
      (is (= 2 (count res)))))

  (testing "5. Алфавит из 1 символа при n = 2: невозможно составить"
    (is (empty? (generate-strings [\a] 2))))

  (testing "6. Отрицательное n"
    (is (empty? (generate-strings [\a \b] -1))))

  (testing "7. Пустой алфавит"
    (is (= [""] (generate-strings [] 0)))
    (is (empty? (generate-strings [] 2))))

  (testing "8. Алфавит задан строками вместо символов"
    (let [res (generate-strings ["x" "y"] 2)
          expected #{"xy" "yx"}]
      (is (= expected (set res))))))
