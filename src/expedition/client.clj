(ns expedition.client
  "Терминальный JLine-клиент: WASD, атаки стрелками и ввод чата."
  (:require [clojure.string :as str])
  (:import
   [java.io BufferedReader BufferedWriter IOException InputStreamReader OutputStreamWriter]
   [java.net Socket]
   [java.nio.charset StandardCharsets]
   [org.jline.reader LineReader LineReaderBuilder Reference Widget]
   [org.jline.terminal Terminal TerminalBuilder]))

(def ^:private key-commands
  {"w" "w"
   "W" "w"
   "a" "a"
   "A" "a"
   "s" "s"
   "S" "s"
   "d" "d"
   "D" "d"
   "\u001b[A" "атакуй север"
   "\u001b[B" "атакуй юг"
   "\u001b[D" "атакуй запад"
   "\u001b[C" "атакуй восток"})

(def ^:private arrow-edit-widgets
  {"\u001b[A" LineReader/UP_LINE_OR_HISTORY
   "\u001b[B" LineReader/DOWN_LINE_OR_HISTORY
   "\u001b[D" LineReader/BACKWARD_CHAR
   "\u001b[C" LineReader/FORWARD_CHAR})

(defn command-for-key
  "Returns the protocol command for a movement or directional-attack key."
  [key]
  (get key-commands key))

(defn- send-line!
  [^BufferedWriter writer line]
  (locking writer
    (.write writer line)
    (.write writer "\n")
    (.flush writer)))

(defn- register-widget!
  [^LineReader reader name f]
  (.put (.getWidgets reader) name
        (reify Widget
          (apply [_] (boolean (f)))))
  (Reference. name))

(defn- bind-key!
  [^LineReader reader key widget]
  (.bind (.get (.getKeyMaps reader) LineReader/MAIN) widget key))

(defn- display-server-line? [line]
  (not (or (str/starts-with? line "видимая_клетка|")
           (str/starts-with? line "видимый_предмет|")
           (str/starts-with? line "событие|движение|")
           (= line "обзор|начало")
           (= line "обзор|конец"))))

(defn- read-server!
  [^LineReader reader ^BufferedReader input running]
  (try
    (loop []
      (when-let [line (.readLine input)]
        (when (display-server-line? line)
          (.printAbove reader line))
        (recur)))
    (catch IOException e
      (when @running
        (.printAbove reader (str "Соединение с сервером закрыто: " (.getMessage e)))))
    (finally
      (reset! running false))))

(defn- interactive-session!
  [^Socket socket ^BufferedWriter output]
  (let [^BufferedReader input (BufferedReader.
                               (InputStreamReader. (.getInputStream socket)
                                                   StandardCharsets/UTF_8))
        ^Terminal terminal (-> (TerminalBuilder/builder)
                               (.system true)
                               (.build))
        ^LineReader reader (-> (LineReaderBuilder/builder)
                               (.terminal terminal)
                               (.build))
        running (atom true)
        chat-mode (atom false)
        chat-opening (atom false)
        server-thread (Thread. #(read-server! reader input running)
                               "expedition-client-reader")]
    (.setDaemon server-thread true)
    (.start server-thread)
    (doseq [[key command] key-commands]
      (let [widget (register-widget!
                    reader
                    (str "expedition-send-" (Integer/toHexString (.hashCode key)))
                    (fn []
                      (cond
                        (or @chat-mode
                            (pos? (.length (.getBuffer reader))))
                        (if (= 1 (count key))
                          (.write (.getBuffer reader) (int (first key)))
                          (.callWidget reader (get arrow-edit-widgets key)))
                        :else
                        (send-line! output command))
                      true))]
        (bind-key! reader key widget)))
    (doseq [[key command] [["t" "t"] ["T" "t"]]]
      (let [widget (register-widget!
                    reader
                    (str "expedition-chat-" (int (first key)))
                    (fn []
                      (if (or @chat-mode (pos? (.length (.getBuffer reader))))
                        (.write (.getBuffer reader) (int (first key)))
                        (do
                          (send-line! output command)
                          (reset! chat-mode true)
                          (reset! chat-opening true)
                          (.clear (.getBuffer reader))
                          (.callWidget reader LineReader/ACCEPT_LINE)))
                      true))]
        (bind-key! reader key widget)))
    (try
      (while @running
        (try
          (let [line (.readLine reader (if @chat-mode "Чат> " "> "))]
            (if @chat-opening
              (reset! chat-opening false)
              (if @chat-mode
                (do
                  (send-line! output line)
                  (reset! chat-mode false))
                (when-not (str/blank? line)
                  (send-line! output line)))))
          (catch org.jline.reader.EndOfFileException _
            (reset! running false))
          (catch org.jline.reader.UserInterruptException _
            (reset! running false))))
      (finally
        (reset! running false)
        (.close socket)
        (.close terminal)))))

(defn run-client
  "Connects to the game server, identifies the player, and starts the JLine client."
  [host port name]
  (let [^Socket socket (Socket. ^String host (int port))]
    (with-open [^BufferedWriter output
                (BufferedWriter.
                 (OutputStreamWriter. (.getOutputStream socket)
                                      StandardCharsets/UTF_8))]
      (try
        (send-line! output (str "имя " name))
        (interactive-session! socket output)
        (finally
          (when-not (.isClosed socket)
            (.close socket)))))))

(defn -main
  "Connects to host/port, prompting for a player name when omitted.

  Usage: clojure -M:client [host] [port] [name]"
  [& args]
  (let [[host port name] args
        host (or host "127.0.0.1")
        port (if port (Integer/parseInt port) 7777)]
    (if name
      (run-client host port name)
      (do
        (print "Имя игрока: ")
        (flush)
        (let [name (read-line)]
        (when (str/blank? name)
          (throw (ex-info "Player name must not be empty" {})))
          (run-client host port name))))))
