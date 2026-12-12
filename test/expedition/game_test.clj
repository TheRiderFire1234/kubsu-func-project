(ns expedition.game-test
  (:require [clojure.test :refer :all]
            [expedition.game :as g]))

(defn reset-state! []
  (dosync
   (alter g/game-state (constantly {:map {}
                                    :players {"p1" {:x 1 :y 1 :hp 10 :inventory [] :name "Игрок" :is-chatting false}}
                                    :enemies {"guard" {:x 1 :y 2 :hp 6 :dmg 1 :type "normal"}}
                                    :items []
                                    :quest {:stations #{}}}))))

;; 1. Тест движения и стен
(deftest test-movement
  (reset-state!)
  (testing "Игрок не может пройти сквозь границу (0,0)"
    (let [result (g/move-player "p1" "north")] 
      (is (= 1 (:y (g/get-player-pos "p1"))) "Игрок остался на месте")
      (is (re-find #"стена" (:line (first (:deliveries result)))))))
  
  (testing "Игрок может пройти на свободную клетку"
    (g/move-player "p1" "east")
    (is (= 2 (:x (g/get-player-pos "p1"))) "Игрок сдвинулся на восток")))

;; 2. Тест боя (кулаки и оружие)
(deftest test-combat
  (reset-state!)
  (testing "Ближний бой (кулаки)"
    (dosync (alter g/game-state assoc-in [:players "p1" :hp] 10))
    (g/attack-enemy "p1" "guard") ;; Враг на (1,2), игрок на (1,1) - дистанция 1
    (is (= 5 (get-in @g/game-state [:enemies "guard" :hp])) "Враг получил 1 урон"))
  
  (testing "Стрельба из пистолета"
    (reset-state!)
    (dosync (alter g/game-state assoc-in [:players "p1"] {:x 1 :y 1 :hp 10 :inventory ["pistol" "ammo"] :name "Игрок" :is-chatting false}))
    (g/attack-enemy "p1" "guard") ;; Враг на (1,2), дистанция 1. 
    (is (= 3 (get-in @g/game-state [:enemies "guard" :hp])) "Враг получил 3 урона от пистолета")
    (is (= 0 (count (filter #{"ammo"} (get-in @g/game-state [:players "p1" :inventory])))) "Патрон израсходован")))

;; 3. Тест квеста (Дверь)
(deftest test-quest-door
  (reset-state!)
  (testing "Дверь заблокирована без подстанций"
    (is (true? (g/is-blocked? 15 17))))
  (testing "Дверь открывается после двух подстанций"
    (dosync (alter g/game-state assoc-in [:quest :stations] #{"A" "B"}))
    (is (false? (g/is-blocked? 15 17)))))