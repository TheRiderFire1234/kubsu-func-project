(ns expedition.server
  "TCP-транспорт: управление подключениями и доставка ответов игрового API."
  (:require [clojure.java.io :as io])
  (:import
   [java.io ByteArrayOutputStream IOException]
   [java.net InetAddress ServerSocket Socket SocketException]
   [java.nio ByteBuffer]
   [java.nio.charset CodingErrorAction StandardCharsets]
   [java.util.concurrent LinkedBlockingQueue]
   [java.util.concurrent ExecutorService Executors ThreadFactory TimeUnit]))

(def default-port 7777)
(def max-line-bytes 4096)
(def default-bot-name "Лестрейд")

(defn- println-utf8!
  [line]
  (let [bytes (.getBytes (str line "\n") StandardCharsets/UTF_8)]
    (.write ^java.io.PrintStream System/out bytes 0 (alength bytes))
    (.flush ^java.io.PrintStream System/out)))

(defonce ^:private server-state
  (atom nil))

(def ^:private stop-sending (Object.))

(defn- daemon-thread-factory
  []
  (let [counter (atom 0)]
    (reify ThreadFactory
      (newThread [_ runnable]
        (doto (Thread. runnable
                        (str "expedition-server-" (swap! counter inc)))
          (.setDaemon true))))))

(defn- close-socket!
  [^Socket socket]
  (when socket
    (try
      (.close socket)
      (catch IOException _))))

(defn- close-client!
  [client]
  (.offer ^LinkedBlockingQueue (:outbox client) stop-sending)
  (close-socket! (:socket client)))

(defn- enqueue-batch!
  [client lines]
  (when (and (seq lines)
             (not (.isClosed ^Socket (:socket client))))
    (let [sent (promise)]
      (when (.offer ^LinkedBlockingQueue (:outbox client)
                    {:lines (vec lines) :sent sent})
        sent))))

(defn- send-final-batch!
  [client lines]
  (when-let [sent (enqueue-batch! client lines)]
    (deref sent 2000 nil)))

(defn- send-loop!
  [client]
  (let [^Socket socket (:socket client)
        ^LinkedBlockingQueue outbox (:outbox client)]
    (try
      (with-open [output (.getOutputStream socket)]
        (loop []
          (when-not (.isClosed socket)
            (let [batch (.take outbox)]
              (when-not (identical? stop-sending batch)
                (doseq [line (:lines batch)]
                  (.write output (.getBytes ^String line StandardCharsets/UTF_8))
                  (.write output (int \newline)))
                (.flush output)
                (deliver (:sent batch) true)
                (recur))))))
      (catch InterruptedException _
        (.interrupt (Thread/currentThread)))
      (catch IOException e
        (when-not (.isClosed socket)
          (binding [*out* *err*]
            (println "expedition.server: client write error:" (.getMessage e))))))))

(defn- decode-line
  [^bytes bytes length]
  (let [decoder (doto (.newDecoder StandardCharsets/UTF_8)
                  (.onMalformedInput CodingErrorAction/REPORT)
                  (.onUnmappableCharacter CodingErrorAction/REPORT))]
    (.toString (.decode decoder (ByteBuffer/wrap bytes 0 length)))))

(defn- read-line-utf8
  "Reads one LF-delimited UTF-8 line, rejecting malformed or oversized input."
  [^Socket socket]
  (let [input (.getInputStream socket)
        bytes (ByteArrayOutputStream.)]
    (loop []
      (let [byte (.read input)]
        (cond
          (= byte -1)
          (when (pos? (.size bytes))
            (when (> (.size bytes) max-line-bytes)
              (throw (ex-info "TCP input line exceeds 4096 bytes"
                              {:type ::line-too-long})))
            (decode-line (.toByteArray bytes) (.size bytes)))

          (= byte 10)
          (let [line-bytes (.toByteArray bytes)
                length (alength line-bytes)
                content-length (if (and (pos? length)
                                        (= 13 (bit-and 0xff (aget line-bytes (dec length)))))
                                 (dec length)
                                 length)]
            (when (> content-length max-line-bytes)
              (throw (ex-info "TCP input line exceeds 4096 bytes"
                              {:type ::line-too-long})))
            (decode-line line-bytes content-length))

          :else
          (do
            (.write bytes byte)
            (when (and (not= byte 13)
                       (> (.size bytes) max-line-bytes))
              (throw (ex-info "TCP input line exceeds 4096 bytes"
                              {:type ::line-too-long})))
            (recur)))))))

(defn- remove-connection!
  [descriptor connection-id]
  (swap! (:connections descriptor) dissoc connection-id))

(defn- add-connection!
  [descriptor connection-id client]
  (swap! (:connections descriptor) assoc connection-id client))

(defn- valid-player-name?
  [name]
  (let [^String name name
        length (.codePointCount name 0 (.length name))]
    (and (<= 1 length 24)
         (not-any? (fn [code-point]
                     (or (= code-point (int \|))
                         (Character/isWhitespace (int code-point))
                         (Character/isSpaceChar (int code-point))
                         (Character/isISOControl (int code-point))))
                   (.toArray (.codePoints name))))))

(defn- game-api
  [descriptor]
  (or (:game-api descriptor)
      {:join-player (requiring-resolve 'expedition.game/join-player)
       :handle-command (requiring-resolve 'expedition.game/handle-command)
       :leave-player (requiring-resolve 'expedition.game/leave-player)}))

(defn- deliver-result!
  [descriptor result]
  (let [deliveries (:deliveries result)]
    (when-not (sequential? deliveries)
      (throw (ex-info "Game API result must contain sequential :deliveries"
                      {:result result})))
    (doseq [{:keys [recipients line] :as delivery} deliveries]
      (when-not (and (sequential? recipients)
                     (every? string? recipients)
                     (string? line)
                     (not (re-find #"[\r\n]" line)))
        (throw (ex-info "Game API returned an invalid delivery"
                        {:delivery delivery}))))
    (doseq [[player-id client] @(:player-clients descriptor)]
      (let [lines (keep (fn [{:keys [recipients line]}]
                          (when (some #{player-id} recipients)
                            line))
                        deliveries)]
        (enqueue-batch! client lines)))))

(defn- disconnect-player!
  [descriptor client]
  (when-let [player-id @(:player-id client)]
    (swap! (:player-clients descriptor) dissoc player-id)
    (try
      (deliver-result! descriptor
                       ((:leave-player (game-api descriptor)) player-id))
      (catch Exception e
        (binding [*out* *err*]
          (println "expedition.server: leave-player failed:" (.getMessage e)))))))

(defn- handle-game-client!
  [descriptor client]
  (let [socket (:socket client)
        first-line (read-line-utf8 socket)]
    (when-not first-line
      (throw (ex-info "Client disconnected before sending its name" {})))
    (if-not (.startsWith ^String first-line "имя ")
      (send-final-batch! client ["ошибка|Ожидается имя <имя>"])
      (let [name (subs first-line 4)]
        (if-not (valid-player-name? name)
          (send-final-batch! client ["ошибка|Некорректное имя"])
          (let [api (game-api descriptor)
                result ((:join-player api) name)]
            (if-let [error-line (:error-line result)]
              (send-final-batch! client [error-line])
              (let [player-id (:player-id result)]
                (when-not (and (string? player-id) (seq player-id))
                  (throw (ex-info "Game API join result must contain :player-id"
                                  {:result result})))
                (reset! (:player-id client) player-id)
                (swap! (:player-clients descriptor) assoc player-id client)
                (deliver-result! descriptor result)
                (loop []
                  (when-let [line (read-line-utf8 socket)]
                    (deliver-result!
                     descriptor
                     ((:handle-command api) player-id line))
                    (recur)))))))))))

(defn- run-client!
  [descriptor connection-id client client-handler]
  (try
    (if client-handler
      (client-handler (:socket client))
      (handle-game-client! descriptor client))
    (catch Exception e
      (if (.isClosed ^Socket (:socket client))
        nil
        (binding [*out* *err*]
          (println "expedition.server: client handler error:" (.getMessage e)))))
    (finally
      (disconnect-player! descriptor client)
      (close-client! client)
      (remove-connection! descriptor connection-id))))

(defn- accept-loop!
  [descriptor]
  (let [^ServerSocket server-socket (:server-socket descriptor)
        ^ExecutorService executor (:executor descriptor)
        client-handler (:client-handler descriptor)]
    (while (and (not (.isClosed server-socket)) (not (.isShutdown executor)))
      (try
        (let [socket (.accept server-socket)
              connection-id (java.util.UUID/randomUUID)
              client {:socket socket
                      :outbox (LinkedBlockingQueue.)
                      :player-id (atom nil)}]
          (if (.isShutdown executor)
            (close-client! client)
            (do
              (add-connection! descriptor connection-id client)
              (.execute executor #(send-loop! client))
              (.execute executor
                        #(run-client! descriptor connection-id client client-handler)))))
        (catch SocketException _
          (when (and (not (.isClosed server-socket))
                     (not (.isShutdown executor)))
            (binding [*out* *err*]
              (println "expedition.server: accept socket closed unexpectedly"))))
        (catch IOException e
          (when (not (.isClosed server-socket))
            (binding [*out* *err*]
              (println "expedition.server: accept error:" (.getMessage e)))))))))

(defn start-server
  "Starts the TCP server.

  Options:
  - :host          bind address, default \"0.0.0.0\"
  - :backlog       TCP accept backlog, default 50
  - :client-handler optional function called with each accepted java.net.Socket
  - :game-api optional map of :join-player, :handle-command, and :leave-player functions"
  ([]
   (start-server default-port {}))
  ([port]
   (start-server port {}))
  ([port options]
   (let [port (long port)
         host (get options :host "0.0.0.0")
         backlog (long (get options :backlog 50))
         client-handler (:client-handler options)
         address (InetAddress/getByName host)
         ^ServerSocket server-socket (ServerSocket. port backlog address)
         executor (Executors/newCachedThreadPool (daemon-thread-factory))
         descriptor {:server-socket server-socket
                     :executor executor
                     :connections (atom {})
                     :player-clients (atom {})
                     :client-handler client-handler
                     :game-api (:game-api options)
                     :port (.getLocalPort server-socket)
                     :host host
                     :accept-thread nil}
         accept-future (future (accept-loop! descriptor))]
     (let [server (assoc descriptor :accept-thread accept-future)]
       (reset! server-state server)
       server))))

(defn stop-server
  "Stops the server and closes every active client connection."
  ([]
   (stop-server @server-state))
  ([server]
   (when server
     (let [^ServerSocket server-socket (:server-socket server)
           ^ExecutorService executor (:executor server)
           accept-thread (:accept-thread server)]
       (when-not (.isClosed server-socket)
         (try
           (.close server-socket)
           (catch IOException _)))
       (doseq [[_ client] @(:connections server)]
         (close-client! client))
       (reset! (:connections server) {})
       (reset! (:player-clients server) {})
       (when-not (.isShutdown executor)
         (.shutdownNow executor))
       (when (future? accept-thread)
         (future-cancel accept-thread)))
     (when (= server @server-state)
       (reset! server-state nil))
     true)))

(defn server-running?
  ([] (server-running? @server-state))
  ([server]
   (boolean
    (and server
         (let [^ServerSocket server-socket (:server-socket server)]
           (and (not (.isClosed server-socket))
                (.isBound server-socket)))))))

(defn- swipl-executable
  []
  (or (not-empty (System/getenv "SWIPL_EXECUTABLE"))
      (when-let [program-files (System/getenv "ProgramFiles")]
        (let [installed (io/file program-files "swipl" "bin" "swipl.exe")]
          (when (.isFile installed)
            (.getAbsolutePath installed))))
      "swipl"))

(defn- start-auto-bot!
  [port mode]
  (let [strategy-file (io/file "bot_strategy.pl")]
    (when-not (.isFile strategy-file)
      (throw (ex-info "Cannot find bot_strategy.pl; start the server from the project root"
                      {:path (.getAbsolutePath strategy-file)})))
    (let [goal (format "start_autonomous_bot('127.0.0.1', %d, '%s', %s)"
                       (long port)
                       default-bot-name
                       (name mode))
          command [(swipl-executable)
                   "-q"
                   "-s" (.getAbsolutePath strategy-file)
                   "-g" goal
                   "-t" "halt"]
          builder (ProcessBuilder. ^java.util.List command)]
      (.inheritIO builder)
      (try
        (.start builder)
        (catch IOException e
          (throw (ex-info "Failed to start SWI-Prolog for the autonomous bot; install it or set SWIPL_EXECUTABLE"
                          {:executable (first command)}
                          e)))))))

(defn- stop-auto-bot!
  [^Process bot-process]
  (when (and bot-process (.isAlive bot-process))
    (.destroy bot-process)
    (when-not (.waitFor bot-process 2 TimeUnit/SECONDS)
      (.destroyForcibly bot-process)
      (.waitFor bot-process)))
  nil)

(def ^:private server-usage
  "Usage: expedition.server [port] [--bot [fast|slow]]")

(defn parse-server-args
  [args]
  (let [args (vec args)
        bot-indices (keep-indexed (fn [index arg]
                                    (when (= "--bot" arg) index))
                                  args)
        bot-index (first bot-indices)
        bot-enabled? (some? bot-index)
        next-arg (when bot-enabled? (get args (inc bot-index)))
        mode-arg (when (#{"fast" "slow"} next-arg) next-arg)
        consumed-indices (cond-> #{}
                           bot-enabled? (conj bot-index)
                           mode-arg (conj (inc bot-index)))
        remaining (keep-indexed (fn [index arg]
                                  (when-not (contains? consumed-indices index)
                                    arg))
                                args)
        port-args (remove #(.startsWith ^String % "--") remaining)
        unknown-options (filter #(.startsWith ^String % "--") remaining)
        invalid-mode? (and bot-enabled?
                           next-arg
                           (not mode-arg)
                           (not (re-matches #"-?\d+" next-arg)))]
    (when (or (> (count bot-indices) 1)
              (> (count port-args) 1)
              (seq unknown-options)
              invalid-mode?)
      (throw (ex-info server-usage {:args args})))
    {:port (if-let [port-arg (first port-args)]
             (try
               (Long/parseLong port-arg)
               (catch NumberFormatException e
                 (throw (ex-info server-usage {:args args} e))))
             default-port)
     :bot-mode (when bot-enabled?
                 (keyword (or mode-arg "fast")))}))

(defn connection-count
  ([] (connection-count @server-state))
  ([server]
   (if server
     (count @(:connections server))
     0)))

(defn -main
  [& args]
  (let [{:keys [port bot-mode]} (parse-server-args args)
        server (start-server port)
        bot-process (atom nil)]
    (try
      (when bot-mode
        (reset! bot-process (start-auto-bot! (:port server) bot-mode)))
      (println "Expedition TCP server listening on port" (:port server))
      (when bot-mode
        (println-utf8! (str "Autonomous Prolog bot starting as "
                            default-bot-name " in " (name bot-mode) " mode")))
      (.addShutdownHook
       (Runtime/getRuntime)
       (Thread. ^Runnable
                (fn []
                  (stop-auto-bot! @bot-process)
                  (stop-server server))))
      (while (server-running? server)
        (when (and @bot-process (not (.isAlive ^Process @bot-process)))
          (throw (ex-info "The autonomous bot process exited unexpectedly"
                          {:exit-code (.exitValue ^Process @bot-process)})))
        (Thread/sleep 1000))
      (finally
        (stop-auto-bot! @bot-process)
        (stop-server server)))))
