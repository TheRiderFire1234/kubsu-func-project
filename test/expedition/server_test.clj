(ns expedition.server-test
  (:require [clojure.test :refer :all]
            [expedition.game :as game]
            [expedition.server :as server])
  (:import [java.io BufferedReader BufferedWriter InputStreamReader OutputStreamWriter]
           [java.net Socket]
           [java.nio.charset StandardCharsets]))

(use-fixtures :each
  (fn [test-fn]
    (server/stop-server)
    (try
      (test-fn)
      (finally
        (server/stop-server)))))

(deftest starts-and-stops-server
  (let [instance (server/start-server 0)]
    (try
      (is (server/server-running? instance))
      (is (pos? (:port instance)))
      (server/stop-server instance)
      (is (false? (server/server-running? instance)))
      (finally
        (server/stop-server instance)))))

(deftest accepts-and-closes-a-client
  (let [handler-called (promise)
        instance (server/start-server
                  0
                  {:client-handler
                   (fn [^Socket socket]
                     (deliver handler-called true)
                     (.getInputStream socket)
                     (Thread/sleep 500))})]
    (with-open [socket (Socket. "127.0.0.1" (:port instance))]
      (is (true? (deref handler-called 2000 false)))
      (is (= 1 (server/connection-count instance))))))

(defn- game-api-fixture
  []
  (let [next-id (atom 0)
        commands (atom [])
        api {:join-player
             (fn [name]
               (let [player-id (str "player" (swap! next-id inc))]
                 {:player-id player-id
                  :deliveries [{:recipients [player-id]
                                :line (str "привет|" player-id "|" name)}]}))
             :handle-command
             (fn [player-id line]
               (swap! commands conj [player-id line])
               {:deliveries
                [{:recipients [player-id]
                  :line (str "ответ|ок|" line)}
                 {:recipients [player-id "player2"]
                  :line (str "событие|общая|" line)}
                 {:recipients ["player2"]
                  :line (str "событие|для_player2|" line)}]})
             :leave-player (fn [_] {:deliveries []})}]
    {:api api :commands commands}))

(defn- open-client
  [port]
  (let [socket (Socket. "127.0.0.1" port)]
    (.setSoTimeout socket 2000)
    {:socket socket
     :reader (BufferedReader.
              (InputStreamReader. (.getInputStream socket) StandardCharsets/UTF_8))
     :writer (BufferedWriter.
              (OutputStreamWriter. (.getOutputStream socket) StandardCharsets/UTF_8))}))

(defn- send-line!
  [{:keys [^BufferedWriter writer]} line]
  (.write writer (str line "\n"))
  (.flush writer))

(defn- read-line!
  [{:keys [^BufferedReader reader]}]
  (.readLine reader))

(deftest processes-lines-and-routes-game-deliveries
  (let [{:keys [api commands]} (game-api-fixture)
        instance (server/start-server 0 {:game-api api})
        first-client (open-client (:port instance))
        second-client (open-client (:port instance))]
    (try
      (send-line! first-client "имя Иван")
      (is (= "привет|player1|Иван" (read-line! first-client)))
      (send-line! second-client "имя Мария")
      (is (= "привет|player2|Мария" (read-line! second-client)))

      (doseq [line ["d" "атакуй север" "t" "Текст чата"]]
        (send-line! first-client line)
        (is (= (str "ответ|ок|" line) (read-line! first-client)))
        (is (= (str "событие|общая|" line) (read-line! first-client)))
        (is (= (str "событие|общая|" line) (read-line! second-client)))
        (is (= (str "событие|для_player2|" line) (read-line! second-client))))

      (is (= [["player1" "d"]
              ["player1" "атакуй север"]
              ["player1" "t"]
              ["player1" "Текст чата"]]
             @commands))
      (finally
        (.close ^Socket (:socket first-client))
        (.close ^Socket (:socket second-client))
        (server/stop-server instance)))))

(deftest accepts-crlf-and-counts-name-code-points
  (let [{:keys [api]} (game-api-fixture)
        instance (server/start-server 0 {:game-api api})
        client (open-client (:port instance))
        name (apply str (repeat 24 "😀"))]
    (try
      (.write ^BufferedWriter (:writer client) (str "имя " name "\r\n"))
      (.flush ^BufferedWriter (:writer client))
      (is (= (str "привет|player1|" name) (read-line! client)))
      (finally
        (.close ^Socket (:socket client))
        (server/stop-server instance)))))

(deftest rejects-invalid-player-name
  (let [{:keys [api]} (game-api-fixture)
        instance (server/start-server 0 {:game-api api})
        client (open-client (:port instance))]
    (try
      (send-line! client "имя Имя с пробелом")
      (is (= "ошибка|Некорректное имя" (read-line! client)))
      (is (= -1 (.read ^BufferedReader (:reader client))))
      (finally
        (.close ^Socket (:socket client))
        (server/stop-server instance)))))

(deftest closes-connection-for-oversized-lines
  (let [{:keys [api]} (game-api-fixture)
        instance (server/start-server 0 {:game-api api})
        client (open-client (:port instance))]
    (try
      (send-line! client (str "имя " (apply str (repeat 4096 "a"))))
      (is (= -1 (.read ^BufferedReader (:reader client))))
      (finally
        (.close ^Socket (:socket client))
        (server/stop-server instance)))))

(deftest integrates-server-with-real-game-api
  (let [instance (server/start-server 0)
        client (open-client (:port instance))
        player-id (atom nil)]
    (try
      (send-line! client "имя Иван")
      (let [welcome (read-line! client)
            id (second (clojure.string/split welcome #"\|"))]
        (reset! player-id id)
        (is (= (str "привет|" id "|Иван") welcome))
        (is (= {:x 1 :y 1 :hp 10}
               (game/get-player-pos id)))
        (send-line! client "d")
        (is (= "ответ|ок|Вы переместились на 2,1" (read-line! client)))
        (is (= {:x 2 :y 1 :hp 10}
               (game/get-player-pos id))))
      (.close ^Socket (:socket client))
      (loop [attempt 0]
        (when (and (< attempt 20)
                   (game/get-player-pos @player-id))
          (Thread/sleep 10)
          (recur (inc attempt))))
      (is (nil? (game/get-player-pos @player-id)))
      (finally
        (.close ^Socket (:socket client))
        (server/stop-server instance)))))
