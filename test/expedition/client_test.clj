(ns expedition.client-test
  (:require [clojure.test :refer :all]
            [expedition.client :as client]))

(deftest maps-keyboard-shortcuts-to-protocol-commands
  (is (= {"w" "w"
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
          "\u001b[C" "атакуй восток"}
         (into {}
               (map (fn [key] [key (client/command-for-key key)]))
               ["w" "W" "a" "A" "s" "S" "d" "D"
                "\u001b[A" "\u001b[B" "\u001b[D" "\u001b[C"])))
  (is (nil? (client/command-for-key "x"))))
