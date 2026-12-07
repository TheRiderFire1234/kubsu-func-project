(ns expedition.server
  (:import
   [java.io IOException]
   [java.net InetAddress ServerSocket Socket SocketException]
   [java.util.concurrent ExecutorService Executors ThreadFactory]))

(def default-port 7777)

(defonce ^:private server-state
  (atom nil))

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

(defn- remove-connection!
  [descriptor connection-id]
  (swap! (:connections descriptor) dissoc connection-id))

(defn- add-connection!
  [descriptor connection-id ^Socket socket]
  (swap! (:connections descriptor) assoc connection-id socket))

(defn- run-client!
  [descriptor connection-id ^Socket socket client-handler]
  (try
    (if client-handler
      (client-handler socket)
      (close-socket! socket))
    (catch Exception e
      (if (.isClosed socket)
        nil
        (binding [*out* *err*]
          (println "expedition.server: client handler error:" (.getMessage e)))))
    (finally
      (close-socket! socket)
      (remove-connection! descriptor connection-id))))

(defn- accept-loop!
  [descriptor]
  (let [^ServerSocket server-socket (:server-socket descriptor)
        ^ExecutorService executor (:executor descriptor)
        client-handler (:client-handler descriptor)]
    (while (and (not (.isClosed server-socket)) (not (.isShutdown executor)))
      (try
        (let [socket (.accept server-socket)
              connection-id (java.util.UUID/randomUUID)]
          (if (.isShutdown executor)
            (close-socket! socket)
            (do
              (add-connection! descriptor connection-id socket)
              (.execute executor
                        #(run-client! descriptor connection-id socket client-handler)))))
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
  - :client-handler function called with each accepted java.net.Socket"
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
                     :client-handler client-handler
                     :port (.getLocalPort server-socket)
                     :host host
                     :accept-thread nil}
         accept-future (future (accept-loop! descriptor))]
     (reset! server-state descriptor)
     (assoc descriptor :accept-thread accept-future))))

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
       (doseq [[_ ^Socket socket] @(:connections server)]
         (close-socket! socket))
       (reset! (:connections server) {})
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

(defn connection-count
  ([] (connection-count @server-state))
  ([server]
   (if server
     (count @(:connections server))
     0)))

(defn -main
  [& args]
  (let [port (if (seq args) (Long/parseLong (first args)) default-port)]
    (start-server port)
    (println "Expedition TCP server listening on port" port)
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. ^Runnable #(stop-server)))
    (while (server-running?)
      (Thread/sleep 1000))))
