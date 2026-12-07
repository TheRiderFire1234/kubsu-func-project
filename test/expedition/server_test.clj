(ns expedition.server-test
  (:require [clojure.test :refer :all]
            [expedition.server :as server])
  (:import [java.net Socket]))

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
