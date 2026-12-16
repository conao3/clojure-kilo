(ns kilo.core-test
  (:require
   [clojure.string :as string]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [kilo.core :as core])
  (:import
   [java.io BufferedReader FileNotFoundException StringReader StringWriter]
   [java.nio.file Files]
   [java.nio.file.attribute FileAttribute]))

(use-fixtures
  :each
  (fn [test]
    (let [state [core/cx core/cy core/rx core/rowoff core/coloff
                 core/screen-rows core/screen-columns core/row core/numrows
                 core/filename core/tab-stop core/debugp core/debug-str
                 core/show-line-numbers?]
          saved (mapv deref state)]
      (try
        (test)
        (finally
          (doseq [[state-atom value] (map vector state saved)]
            (reset! state-atom value)))))))

(defn- setup [lines]
  (reset! core/cx 0)
  (reset! core/cy 0)
  (reset! core/rx 0)
  (reset! core/rowoff 0)
  (reset! core/coloff 0)
  (reset! core/screen-rows 23)
  (reset! core/screen-columns 80)
  (reset! core/row (mapv core/chars->Row lines))
  (reset! core/numrows (count lines))
  (reset! core/show-line-numbers? false))

(defn- keyboard [s]
  (BufferedReader. (StringReader. s)))

(defn- screen []
  (let [output (StringWriter.)]
    (binding [*out* output]
      (core/editor-refresh-screen))
    (str output)))

(defn- press [s]
  (core/editor-process-keypress (keyboard s))
  (screen)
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

(deftest tab-expansion
  (testing "renders to the same columns that cursor movement uses"
    (doseq [[line rendered positions] [["\t" "        " [0 8]]
                                       ["1234567\tX" "1234567 X" [0 1 2 3 4 5 6 7 8 9]]
                                       ["12345678\tX" "12345678        X" [0 1 2 3 4 5 6 7 8 16 17]]
                                       ["\t\tX" "                X" [0 8 16 17]]]]
      (let [row (core/chars->Row line)]
        (is (= rendered (:render row)))
        (is (= (count rendered) (:rsize row)))
        (is (= positions (mapv #(core/editor-row-cx-to-rx row %) (range (inc (count line)))))))))
  (testing "honors a different tab stop"
    (reset! core/tab-stop 4)
    (let [row (core/chars->Row "abc\tX")]
      (is (= "abc X" (:render row)))
      (is (= 4 (core/editor-row-cx-to-rx row 4))))))

(deftest navigation-keys
  (doseq [[suffix key] [["[A" core/ARROW-UP] ["[B" core/ARROW-DOWN]
                        ["[C" core/ARROW-RIGHT] ["[D" core/ARROW-LEFT]
                        ["OA" core/ARROW-UP] ["OD" core/ARROW-LEFT]
                        ["OH" core/HOME-KEY] ["OF" core/END-KEY]
                        ["[1~" core/HOME-KEY] ["[3~" core/DEL-KEY]
                        ["[4~" core/END-KEY] ["[5~" core/PAGE-UP]
                        ["[6~" core/PAGE-DOWN] ["[7~" core/HOME-KEY]
                        ["[8~" core/END-KEY] ["[1;5H" core/BUFFER-START]
                        ["[1;5F" core/BUFFER-END] ["[7;5~" core/BUFFER-START]
                        ["[8;5~" core/BUFFER-END]]]
    (let [input (keyboard (str "\u001b" suffix \q))]
      (is (= key (core/editor-read-key input)) suffix)
      (is (= (int \q) (core/editor-read-key input)) suffix))))

(deftest unsupported-escape-preserves-following-keys
  (doseq [prefix ["\u001b" "\u001b[15~" "\u001b[1;2A" "\u001b[1" "\u001bO"]]
    (let [input (keyboard (str prefix (char (core/ctrl-key \q))))]
      (is (= 27 (core/editor-read-key input)) prefix)
      (is (= -1 (core/editor-process-keypress input)) prefix)))
  (let [input (keyboard "\u001bx\u001b[C")]
    (is (= 27 (core/editor-read-key input)))
    (is (= (int \x) (core/editor-read-key input)))
    (is (= core/ARROW-RIGHT (core/editor-read-key input)))))

(deftest whole-buffer-navigation
  (setup ["abc" "de" "" "last"])
  (reset! core/screen-rows 2)
  (reset! core/cx 2)
  (reset! core/cy 1)
  (is (= [4 3 2] (press "\u001b[1;5F")))
  (is (= [0 0 0] (press "\u001b[1;5H")))
  (setup [])
  (is (= [0 0 0] (press "\u001b[8;5~")))
  (is (= [0 0 0] (press "\u001b[7;5~"))))

(deftest crossing-the-end-of-the-buffer
  (setup ["x"])
  (is (= [1 0 0] (press "\u001b[C")))
  (is (= [0 1 0] (press "\u001b[C")))
  (is (= [0 1 0] (press "\u001b[B")))
  (is (= [1 0 0] (press "\u001b[D"))))

(deftest line-numbers-and-horizontal-scrolling
  (setup (vec (repeat 12 "abcdefghijkl")))
  (reset! core/screen-rows 2)
  (reset! core/screen-columns 10)
  (reset! core/cy 9)
  (reset! core/rowoff 9)
  (is (string/includes? (screen) "\u001b[Habcdefghij\u001b[K"))
  (press (str (char (core/ctrl-key \l))))
  (let [output (screen)]
    (is (string/includes? output "\u001b[H10  abcdef\u001b[K\r\n11  abcdef"))
    (is (string/includes? output "\u001b[1;5H\u001b[?25h")))
  (reset! core/cx 10)
  (let [output (screen)]
    (is (= 5 @core/coloff))
    (is (string/includes? output "\u001b[H10  fghijk\u001b[K"))
    (is (string/includes? output "\u001b[1;10H\u001b[?25h")))
  (reset! core/cx 0)
  (press (str (char (core/ctrl-key \l))))
  (is (string/includes? (screen) "\u001b[Habcdefghij"))
  (testing "hides the gutter when it cannot leave room for text"
    (reset! core/screen-columns 4)
    (press (str (char (core/ctrl-key \l))))
    (is (string/includes? (screen) "\u001b[Habcd\u001b[K"))))

(deftest small-terminal-display
  (setup [])
  (reset! core/screen-rows 1)
  (reset! core/screen-columns 4)
  (is (string/includes? (screen) "\u001b[HKilo\u001b[K"))
  (reset! core/screen-columns 10)
  (is (string/includes? (screen) " 0/0\u001b[m"))
  (setup ["x"])
  (reset! core/screen-columns 10)
  (reset! core/filename "a very long synthetic file name")
  (is (string/includes? (screen) " 1/1\u001b[m")))

(defn- with-file [f]
  (let [path (Files/createTempFile "kilo-test-" ".txt" (make-array FileAttribute 0))]
    (try
      (f (.toFile path))
      (finally
        (Files/delete path)))))

(deftest opening-files
  (with-file
    (fn [file]
      (doseq [[contents lines] [["" []] ["\n" [""]] ["a\r\nb\r\n\r\n" ["a" "b" ""]]
                                 ["a\rb" ["a" "b"]] ["\tfirst\nlast" ["\tfirst" "last"]]]]
        (spit file contents)
        (setup ["previous buffer"])
        (reset! core/cx 9)
        (reset! core/coloff 8)
        (reset! core/rowoff 3)
        (core/editor-open file)
        (is (vector? @core/row))
        (is (= lines (mapv :chars @core/row)))
        (is (= (count lines) @core/numrows))
        (is (= file @core/filename))
        (is (= [0 0 0 0 0] (mapv deref [core/cx core/cy core/rx core/rowoff core/coloff]))))
      (let [rows @core/row]
        (is (thrown? FileNotFoundException
                     (core/editor-open (java.io.File. file "missing.txt"))))
        (is (identical? rows @core/row))
        (is (= file @core/filename))))))

(deftest terminal-size
  (doseq [[value expected] [["24  80" [24 80]] ["0\t0" [0 0]]]]
    (with-redefs [core/exec (constantly value)]
      (is (= expected (core/get-window-size)))))
  (doseq [value ["" "24" "not a size"]]
    (with-redefs [core/exec (constantly value)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"terminal size"
                            (core/get-window-size)))))
  (with-redefs [core/get-window-size (constantly [0 0])]
    (core/init-editor)
    (is (= [23 80] [@core/screen-rows @core/screen-columns]))))

(deftest terminal-cleanup
  (testing "successful quit and failed initialization both restore the terminal"
    (doseq [size [[24 80] [1 80]]]
      (let [restored (atom [])
            output (StringWriter.)]
        (with-redefs [core/enable-raw-mode (constantly "original")
                      core/disable-raw-mode (fn [saved] (swap! restored conj saved))
                      core/get-window-size (constantly size)]
          (binding [*in* (keyboard (str (char (core/ctrl-key \q))))
                    *out* output]
            (if (= 1 (first size))
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"terminal is too short"
                                    (core/-main)))
              (core/-main))))
        (is (= ["original"] @restored))
        (is (string/ends-with? (str output) "\u001b[?25h\u001b[2J\u001b[H")))))
  (testing "failed raw setup attempts restoration"
    (let [calls (atom [])]
      (with-redefs [core/exec (fn [& args]
                                (let [op (nth args 2)]
                                  (swap! calls conj op)
                                  (case op
                                    "-g" "original"
                                    "-brkint" (throw (ex-info "synthetic setup failure" {}))
                                    "original" "")))]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"synthetic setup failure"
                              (core/enable-raw-mode))))
      (is (= ["-g" "-brkint" "original"] @calls)))))
