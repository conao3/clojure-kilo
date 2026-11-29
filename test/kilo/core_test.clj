(ns kilo.core-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [kilo.core :as core]))

(defn- setup [lines]
  (reset! core/cx 0)
  (reset! core/cy 0)
  (reset! core/rx 0)
  (reset! core/rowoff 0)
  (reset! core/coloff 0)
  (reset! core/screen-rows 23)
  (reset! core/screen-columns 80)
  (reset! core/row (mapv core/chars->Row lines))
  (reset! core/numrows (count lines)))

(defn- press [s]
  (core/editor-process-keypress
   (java.io.BufferedReader. (java.io.StringReader. s)))
  (binding [*out* (java.io.StringWriter.)]
    (core/editor-refresh-screen))
  [@core/cx @core/cy @core/rowoff])

(deftest empty-buffer
  (doseq [[name s] {"Up" "\u001b[A" "Down" "\u001b[B"
                    "Right" "\u001b[C" "Left" "\u001b[D"
                    "Home" "\u001b[H" "End" "\u001b[F"
                    "Page Up" "\u001b[5~" "Page Down" "\u001b[6~"}]
    (testing name
      (setup [])
      (is (= [0 0 0] (press s))))))

(deftest end-key
  (testing "moves to the end of the line"
    (setup ["abc" "de"])
    (is (= [3 0 0] (press "\u001b[F"))))
  (testing "stays in place past the last line"
    (setup ["abc" "de"])
    (reset! core/cy 2)
    (is (= [0 2 0] (press "\u001b[F")))))

(deftest vertical-movement
  (testing "Down stops at the last line"
    (setup ["abc" "de"])
    (is (= [0 1 0] (press "\u001b[B")))
    (is (= [0 1 0] (press "\u001b[B"))))
  (testing "Page Down goes to the last line"
    (setup ["abc" "de"])
    (is (= [0 1 0] (press "\u001b[6~")))))
