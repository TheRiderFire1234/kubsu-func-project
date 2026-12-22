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

(deftest hides-map-cells-from-the-command-prompt
  (let [display? (ns-resolve 'expedition.client 'display-server-line?)]
    (is (false? (display? "видимая_клетка|2|1|проходима|луг")))
    (is (false? (display? "видимый_предмет|pistol|3|3")))
    (is (false? (display? "видимый_предмет|ammo|3|3|6")))
    (is (false? (display? "обзор|начало")))
    (is (false? (display? "событие|движение|player-524|1|3")))
    (is (true? (display? "ответ|ок|Вы переместились на 2,1")))))
