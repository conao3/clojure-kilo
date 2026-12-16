(ns kilo.core
  (:gen-class)
  (:require
   [clojure.java.io :as io]
   [clojure.string :as string]))


;;; data

(def KILO-VERSION "0.0.1")

(def ARROW-LEFT 1000)
(def ARROW-RIGHT 1001)
(def ARROW-UP 1002)
(def ARROW-DOWN 1003)
(def DEL-KEY 1004)
(def HOME-KEY 1005)
(def END-KEY 1006)
(def PAGE-UP 1007)
(def PAGE-DOWN 1008)
(def BUFFER-START 1009)
(def BUFFER-END 1010)

(def cx (atom 0))
(def cy (atom 0))
(def rx (atom 0))
(def rowoff (atom 0))
(def coloff (atom 0))
(def screen-rows (atom 0))
(def screen-columns (atom 0))
(def numrows (atom 0))

(def tab-stop (atom 8))
(def debugp (atom false))
(def show-line-numbers? (atom false))

(defrecord Row [chars render])
(def row (atom []))                     ; list of Row
(def filename (atom nil))

(def debug-str (atom ""))


;;; utils

(defn ctrl-key [ch]
  (bit-and (byte ch) 0x1f))

(defn exec [& args]
  (let [process (-> (java.lang.ProcessBuilder. (into-array String args))
                    (.redirectInput java.lang.ProcessBuilder$Redirect/INHERIT)
                    (.redirectErrorStream true)
                    (.start))
        output (with-open [out (.getInputStream process)]
                 (string/trim (slurp out)))
        status (.waitFor process)]
    (when-not (zero? status)
      (throw (ex-info (if (string/blank? output) "Terminal command failed" output)
                      {:command (vec args) :exit status})))
    output))

(defn read1 [^java.io.BufferedReader reader]
  (loop [attempt 0]
    (cond
      (.ready reader) (.read reader)
      (< attempt 10) (do (Thread/sleep 20) (recur (inc attempt)))
      :else 0)))


;;; terminal

(defn disable-raw-mode [terminal-config]
  (exec "/usr/bin/env" "stty" terminal-config))

(defn enable-raw-mode []
  (let [config (exec "/usr/bin/env" "stty" "-g")]
    (try
      (exec "/usr/bin/env" "stty" "-brkint" "-icrnl" "-inpck" "-istrip" "-ixon"
            "-opost" "cs8" "-echo" "-icanon" "-iexten" "-isig" "min" "0" "time" "1")
      config
      (catch Exception failure
        (try
          (disable-raw-mode config)
          (catch Exception cleanup-failure
            (.addSuppressed failure cleanup-failure)))
        (throw failure)))))

(def ^:private csi-keys
  {"A" ARROW-UP, "B" ARROW-DOWN, "C" ARROW-RIGHT, "D" ARROW-LEFT
   "H" HOME-KEY, "F" END-KEY, "1~" HOME-KEY, "3~" DEL-KEY
   "4~" END-KEY, "5~" PAGE-UP, "6~" PAGE-DOWN
   "7~" HOME-KEY, "8~" END-KEY
   "1;5H" BUFFER-START, "1;5F" BUFFER-END
   "7;5~" BUFFER-START, "8;5~" BUFFER-END})

(def ^:private ss3-keys
  (select-keys csi-keys ["A" "B" "C" "D" "H" "F"]))

(defn- read-escape-sequence [^java.io.BufferedReader reader]
  (loop [body ""]
    (when (< (count body) 16)
      (.mark reader 1)
      (let [c (read1 reader)]
        (cond
          (<= 0x40 c 0x7e) (str body (char c))
          (<= 0x20 c 0x3f) (recur (str body (char c)))
          ;; Leave a following ordinary control key (such as Ctrl+Q) unread.
          (pos? c) (do (.reset reader) nil))))))

(defn editor-read-key [^java.io.BufferedReader stdin]
  (let [escape 0x1b
        c (read1 stdin)]
    (if (= c escape)
      (do
        (.mark stdin 1)
        (let [prefix (read1 stdin)
              keys (cond
                     (= prefix (int \[)) csi-keys
                     (= prefix (int \O)) ss3-keys)]
          (if keys
            (let [body (read-escape-sequence stdin)]
              (reset! debug-str (str "ESC " (char prefix) (or body "")))
              (get keys body escape))
            (do
              (when (pos? prefix) (.reset stdin))
              escape))))
      c)))

(defn get-window-size []
  (let [size (string/split (exec "/usr/bin/env" "stty" "size") #"\s+")]
    (when-not (and (= 2 (count size)) (every? #(re-matches #"[0-9]+" %) size))
      (throw (ex-info "Could not determine the terminal size" {:size size})))
    (mapv #(Integer/parseInt %) size)))


;;; row operations

(defn- tab-width [column stop]
  (- stop (mod column stop)))

(defn editor-row-cx-to-rx [row cx]
  (let [stop @tab-stop]
    (reduce (fn [column c]
              (+ column (if (= c \tab) (tab-width column stop) 1)))
            0
            (subs (:chars row) 0 cx))))


;;; file i/o

(defn chars->Row [chars]
  (let [render (StringBuilder.)
        stop @tab-stop]
    (doseq [c chars]
      (if (= c \tab)
        (dotimes [_ (tab-width (.length render) stop)]
          (.append render \space))
        (.append render (char c))))
    (map->Row {:size (count chars)
               :rsize (.length render)
               :chars chars
               :render (.toString render)})))

(defn- reset-viewport! []
  (doseq [position [cx cy rx rowoff coloff]]
    (reset! position 0)))

(defn editor-open [filename_]
  (let [rows (with-open [reader (io/reader filename_)]
               (mapv chars->Row (line-seq reader)))]
    (reset! row rows)
    (reset! numrows (count rows))
    (reset-viewport!)
    (reset! filename filename_)))


;;; output

(defn- line-number-width []
  (let [width (+ 2 (count (str @numrows)))]
    (if (and @show-line-numbers? (pos? @numrows) (< width @screen-columns))
      width
      0)))

(defn editor-scroll []
  (let [width (- @screen-columns (line-number-width))]
    (reset! rx 0)
    (when (< @cy @numrows)
      (reset! rx (editor-row-cx-to-rx (nth @row @cy) @cx)))
    (when (< @cy @rowoff)
      (reset! rowoff @cy))
    (when (<= (+ @rowoff @screen-rows) @cy)
      (reset! rowoff (inc (- @cy @screen-rows))))
    (when (< @rx @coloff)
      (reset! coloff @rx))
    (when (<= (+ @coloff width) @rx)
      (reset! coloff (inc (- @rx width))))))

(defn editor-draw-rows [^java.io.Writer buf]
  (let [gutter (line-number-width)
        width (- @screen-columns gutter)]
    (dotimes [i @screen-rows]
      (let [filerow (+ i @rowoff)]
        (when (pos? gutter)
          (.write buf (format (str "%" (- gutter 2) "s  ")
                              (if (< filerow @numrows) (str (inc filerow)) ""))))
        (if (>= filerow @numrows)
          (if (and (= 0 @numrows) (= i (quot @screen-rows 3)))
            (let [welcome (str "Kilo editor -- version " KILO-VERSION)
                  padding (max 0 (quot (- width (count welcome)) 2))
                  message (str (when (pos? padding)
                                 (str "~" (apply str (repeat (dec padding) " "))))
                               welcome)]
              (.write buf (subs message 0 (min width (count message)))))
            (.write buf "~"))
          (let [trow (nth @row filerow)
                len (:rsize trow)
                start (min len @coloff)
                end (min (+ width @coloff) len)]
            (.write buf (subs (:render trow) start end)))))
      (.write buf "\u001b[K")
      (.write buf "\r\n")))
  (when @debugp
    (let [debug (format "cx: %d, cy: %d, rx: %d, numrows: %d, rowoff: %d, coloff: %d %S" @cx @cy @rx @numrows @rowoff @coloff @debug-str)]
      (.write buf (subs debug 0 (min @screen-columns (count debug))))
      (.write buf "\u001b[K\r\n"))))

(defn editor-draw-status-bar [^java.io.Writer buf]
  (let [width @screen-columns
        label (format "%S - %d lines" (or @filename "[No Name]") @numrows)
        position (format "%d/%d" (min (inc @cy) @numrows) @numrows)
        show-position? (<= (+ 2 (count position)) width)
        label-width (- width (if show-position? (inc (count position)) 0))
        clipped (subs label 0 (min label-width (count label)))]
    (.write buf "\u001b[7m")
    (.write buf clipped)
    (.write buf (apply str (repeat (- width (count clipped) (if show-position? (count position) 0)) " ")))
    (when show-position?
      (.write buf position))
    (.write buf "\u001b[m")))

(defn editor-refresh-screen []
  (editor-scroll)
  (let [buf (java.io.BufferedWriter. *out*)]
    (.write buf "\u001b[?25l")
    (.write buf "\u001b[H")

    (editor-draw-rows buf)
    (editor-draw-status-bar buf)

    (.write buf (format "\u001b[%d;%dH"
                        (inc (- @cy @rowoff))
                        (+ 1 (line-number-width) (- @rx @coloff))))
    (.write buf "\u001b[?25h")
    (.flush buf)))


;;; input

(defn editor-move-cursor [c]
  (cond
    (= c ARROW-LEFT)
    (if (pos? @cx)
      (swap! cx dec)
      (when (pos? @cy)
        (swap! cy dec)
        (reset! cx (:size (nth @row @cy)))))
    (= c ARROW-RIGHT)
    (when (< @cy @numrows)
      (if (< @cx (:size (nth @row @cy)))
        (swap! cx inc)
        (do (swap! cy inc) (reset! cx 0))))
    (= c ARROW-UP) (swap! cy #(max 0 (dec %)))
    (= c ARROW-DOWN)
    (when (< @cy (dec @numrows))
      (swap! cy inc)))
  (when (< @cy @numrows)
    (let [trow (nth @row @cy)]
      (when (< (:size trow) @cx)
        (reset! cx (:size trow)))))
  c)

(defn editor-process-keypress [stdin]
  (let [c (editor-read-key stdin)]
    (cond
      (= c (ctrl-key \q)) -1
      (= c (ctrl-key \l)) (swap! show-line-numbers? not)
      (= c BUFFER-START) (do (reset! cy 0) (reset! cx 0))
      (= c BUFFER-END)
      (when (pos? @numrows)
        (reset! cy (dec @numrows))
        (reset! cx (:size (nth @row @cy))))
      (or
       (= c ARROW-LEFT)
       (= c ARROW-RIGHT)
       (= c ARROW-UP)
       (= c ARROW-DOWN))
      (editor-move-cursor c)
      (= c HOME-KEY) (reset! cx 0)
      (= c END-KEY)
      (when (< @cy @numrows)
        (reset! cx (:size (nth @row @cy))))
      (= c PAGE-UP)
      (do
        (reset! cy @rowoff)
        (dotimes [_ @screen-rows] (editor-move-cursor ARROW-UP)))
      (= c PAGE-DOWN)
      (do
        (reset! cy (max 0 (min (dec @numrows) (dec (+ @rowoff @screen-rows)))))
        (dotimes [_ @screen-rows] (editor-move-cursor ARROW-DOWN)))
      :else c)))


;;; init

(defn init-editor []
  (let [[rows columns] (get-window-size)
        available (- (if (zero? rows) 24 rows) (if @debugp 2 1))]
    (when-not (pos? available)
      (throw (ex-info "The terminal is too short to display the editor"
                      {:rows rows :columns columns})))
    (reset-viewport!)
    (reset! numrows 0)
    (reset! row [])
    (reset! filename nil)
    (reset! screen-rows available)
    (reset! screen-columns (if (zero? columns) 80 columns))))

(defn -main [& args]
  (let [terminal-config (enable-raw-mode)]
    (try
      (init-editor)
      (when-let [path (first args)]
        (editor-open path))
      (let [stdin (java.io.BufferedReader. *in*)]
        (loop [inpt 0]
          (when-not (= inpt -1)
            (editor-refresh-screen)
            (recur (editor-process-keypress stdin)))))
      (finally
        (try
          (print "\u001b[?25h\u001b[2J\u001b[H")
          (flush)
          (finally
            (disable-raw-mode terminal-config)))))))
