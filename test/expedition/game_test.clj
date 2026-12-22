(ns expedition.game-test
  (:require [clojure.test :refer :all]
            [expedition.game :as g]))

(def initial-game-state @g/game-state)

(defn reset-state! []
  (dosync
   (alter g/game-state (constantly {:map {}
                                    :players {"p1" {:x 1 :y 1 :hp 10 :inventory [] :name "Игрок" :is-chatting false}}
                                    :enemies {"guard" {:x 1 :y 2 :hp 6 :dmg 1 :type "normal"}}
                                    :items []
                                    :quest {:stations #{}}
                                    :game-over false}))))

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

(deftest test-enemy-damage-is-reported-to-player
  (reset-state!)
  (let [result (g/handle-command "p1" "ударь guard")
        damage-line (some #(when (re-find #"Враг guard нанёс вам 1 урона" (:line %))
                             (:line %))
                          (:deliveries result))]
    (is (= 9 (get-in @g/game-state [:players "p1" :hp])))
    (is (re-find #"Осталось здоровья: 9" damage-line))))

(deftest test-medkits-are-placed-and-pickable
  (dosync
   (ref-set g/game-state initial-game-state)
   (alter g/game-state assoc-in [:players "p1"]
          {:x 3 :y 17 :hp 10 :inventory [] :name "Игрок" :is-chatting false}))

  (is (= [[3 17] [26 17]]
         (mapv (juxt :x :y)
               (filter #(= "medkit" (:type %)) (:items @g/game-state)))))
  (g/pickup-item "p1" "medkit")
  (dosync (alter g/game-state update-in [:players "p1"] merge {:x 26 :y 17}))
  (g/pickup-item "p1" "medkit")
  (is (= ["medkit" "medkit"] (get-in @g/game-state [:players "p1" :inventory]))))

(deftest test-guidance-is-shown-at-milestones-not-every-move
  (dosync
   (ref-set g/game-state initial-game-state)
   (alter g/game-state assoc-in [:players "p1"]
          {:x 1 :y 1 :hp 10 :inventory [] :name "Игрок" :is-chatting false})
   (alter g/game-state assoc-in [:players "p2"]
          {:x 2 :y 1 :hp 10 :inventory [] :name "Игрок 2" :is-chatting false}))

  (let [hint (g/next-step-hint "p1")
        result (g/handle-command "p1" "d")
        movement-hint (some #(when (re-find #"Следующий шаг:" (:line %)) (:line %))
                            (:deliveries result))]
    (is (re-find #"пистолет" hint))
    (is (re-find #"\(3,3\)" hint))
    (is (nil? movement-hint)))

  (dosync (alter g/game-state update-in [:players "p1"] merge {:x 3 :y 3}))
  (let [result (g/handle-command "p1" "подними пистолет")
        hint-delivery (some #(when (re-find #"^чат\|system\|Система\|Следующий шаг:" (:line %))
                               %)
                            (:deliveries result))
        pickup-hint (:line hint-delivery)]
    (is (re-find #"патроны" pickup-hint))
    (is (re-find #"\(3,3\)" pickup-hint))
    (is (= #{"p1" "p2"}
           (set (:recipients hint-delivery))))))

(deftest test-stepping-onto-loot-shows-pickup-command
  (reset-state!)
  (dosync
   (alter g/game-state update-in [:players "p1"] merge
          {:x 2 :y 3 :inventory ["pistol"]})
   (alter g/game-state assoc :items
          [{:type "ammo" :x 3 :y 3 :count 6}
           {:type "medkit" :x 3 :y 3}]))

  (let [result (g/handle-command "p1" "d")
        loot-line (some #(when (re-find #"На этой клетке есть лут:" (:line %))
                           (:line %))
                        (:deliveries result))]
    (is (re-find #"патроны \(6 шт\.\)" loot-line))
    (is (re-find #"аптечка" loot-line))
    (is (re-find #"подними патроны" loot-line))
    (is (re-find #"подними аптечку" loot-line))))

(deftest test-vision-includes-visible-enemies-and-items
  (reset-state!)
  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 5 :y 5})
   (alter g/game-state assoc :enemies
          {"north_guard" {:x 5 :y 6 :hp 6 :dmg 1 :type "normal"}})
   (alter g/game-state assoc :items
          [{:type "ammo" :x 4 :y 5 :count 6}
           {:type "medkit" :x 6 :y 5}
           {:type "fuse" :x 20 :y 20}]))

  (let [vision (g/format-vision "p1")]
    (is (re-find #"видимый_враг\|north_guard\|5\|6\|6" vision))
    (is (re-find #"видимый_предмет\|ammo\|4\|5\|6" vision))
    (is (re-find #"видимый_предмет\|medkit\|6\|5" vision))
    (is (not (re-find #"видимый_предмет\|fuse\|20\|20" vision)))))

(deftest test-next-step-hint-follows-mission-objectives
  (dosync
   (alter g/game-state assoc-in [:players "p1"]
          {:x 3 :y 10 :hp 10 :inventory ["pistol" "ammo"]
           :name "Игрок" :is-chatting false})
   (alter g/game-state assoc :items [{:type "fuse" :x 3 :y 10}]))
  (is (re-find #"\(3,10\).*подними предохранитель" (g/next-step-hint "p1")))

  (dosync
   (alter g/game-state update-in [:players "p1" :inventory] conj "fuse")
   (alter g/game-state assoc :items [])
   (alter g/game-state assoc-in [:enemies "north_guard"]
          {:x 5 :y 6 :hp 6 :dmg 1 :type "normal"}))
  (is (re-find #"north_guard" (g/next-step-hint "p1")))

  (dosync
   (alter g/game-state update-in [:players "p1" :inventory] conj "fuse")
   (alter g/game-state assoc :enemies {}))
  (is (re-find #"подстанции A" (g/next-step-hint "p1")))

  (dosync
   (alter g/game-state assoc-in [:players "p1" :x] 6)
   (alter g/game-state assoc-in [:players "p1" :y] 17)
   (alter g/game-state assoc-in [:players "p1" :inventory]
          ["pistol" "ammo" "fuse"])
   (alter g/game-state assoc-in [:quest :stations] #{"A"}))
  (is (re-find #"подстанции B" (g/next-step-hint "p1")))

  (dosync
   (alter g/game-state assoc-in [:players "p1" :x] 24)
   (alter g/game-state assoc-in [:players "p1" :y] 17))
  (is (re-find #"установи предохранитель" (g/next-step-hint "p1")))

  (dosync
   (alter g/game-state assoc-in [:quest :stations] #{"A" "B"})
   (alter g/game-state assoc-in [:enemies "core_guard"]
          {:x 15 :y 19 :hp 12 :dmg 1 :type "boss"}))
  (is (re-find #"core_guard" (g/next-step-hint "p1")))

  (dosync
   (alter g/game-state assoc :enemies {})
   (alter g/game-state assoc :items [{:type "core" :x 15 :y 19}]))
  (is (re-find #"подними ядро" (g/next-step-hint "p1")))

  (dosync
   (alter g/game-state update-in [:players "p1" :inventory] conj "core")
   (alter g/game-state assoc :items [])
   (alter g/game-state assoc-in [:players "p1" :x] 27)
   (alter g/game-state assoc-in [:players "p1" :y] 27))
  (is (re-find #"активируй маяк" (g/next-step-hint "p1"))))

(deftest test-fuse-guidance-shows-known-sources
  (reset-state!)
  (dosync
   (alter g/game-state update-in [:players "p1" :inventory] into ["pistol" "ammo"])
   (alter g/game-state assoc :items [])
   (alter g/game-state assoc :enemies {}))

  (let [hint (g/next-step-hint "p1")]
    (is (re-find #"\(3,10\)" hint))
    (is (re-find #"north_guard" hint))
    (is (re-find #"\(5,6\)" hint))))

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

(deftest test-player-combat-uses-weapon-range-and-ammo
  (reset-state!)
  (dosync
   (alter g/game-state assoc :enemies {})
   (alter g/game-state assoc-in [:players "p1"]
          {:x 1 :y 1 :hp 10 :inventory ["pistol" "ammo"]
           :name "Игрок 1" :is-chatting false})
   (alter g/game-state assoc-in [:players "p2"]
          {:x 4 :y 1 :hp 10 :inventory []
           :name "Игрок 2" :is-chatting false}))

  (let [result (g/handle-command "p1" "ударь p2")
        lines (map :line (:deliveries result))]
    (is (= 7 (get-in @g/game-state [:players "p2" :hp])))
    (is (= ["pistol"] (get-in @g/game-state [:players "p1" :inventory])))
    (is (some #(re-find #"Вы нанесли 3 урона игроку Игрок 2" %) lines))
    (is (some #(re-find #"Игрок 1 нанёс вам 3 урона" %) lines)))

  (dosync
   (alter g/game-state update-in [:players "p2"] merge {:x 5 :y 1 :hp 10})
   (alter g/game-state assoc-in [:players "p1" :inventory] ["pistol" "ammo"]))
  (let [result (g/handle-command "p1" "ударь p2")]
    (is (re-find #"Слишком далеко до игрока p2 на клетке \(5,1\)"
                 (:line (first (:deliveries result)))))
    (is (= ["pistol" "ammo"] (get-in @g/game-state [:players "p1" :inventory])))
    (is (= 10 (get-in @g/game-state [:players "p2" :hp])))))

(deftest test-player-combat-kill-respawns-victim-and-preserves-inventory
  (reset-state!)
  (dosync
   (alter g/game-state assoc :enemies {})
   (alter g/game-state assoc-in [:players "p1"]
          {:x 4 :y 1 :hp 10 :inventory ["pistol" "ammo"]
           :name "Атакующий" :is-chatting false})
   (alter g/game-state assoc-in [:players "p2"]
          {:x 1 :y 1 :hp 3 :inventory ["fuse" "pistol"]
           :name "Цель" :is-chatting false}))

  (let [result (g/handle-command "p1" "ударь p2")
        lines (map :line (:deliveries result))
        death-line (some #(when (re-find #"Вас убил игрок Атакующий" %) %) lines)]
    (is (some #(re-find #"Вы убили игрока Цель" %) lines))
    (is (re-find #"клетке \(4,1\)" death-line))
    (is (= {:x 1 :y 1 :hp 10 :inventory ["fuse" "pistol"]}
           (g/get-player-pos "p2")))))

(deftest test-player-cannot-attack-self
  (reset-state!)
  (dosync
   (alter g/game-state assoc :enemies {})
   (alter g/game-state assoc-in [:players "p1" :inventory] ["pistol" "ammo"]))

  (let [result (g/handle-command "p1" "ударь p1")]
    (is (= "ответ|ошибка|Нельзя атаковать себя"
           (:line (first (:deliveries result)))))
    (is (= 10 (get-in @g/game-state [:players "p1" :hp])))
    (is (= ["pistol" "ammo"] (get-in @g/game-state [:players "p1" :inventory])))))

(deftest test-player-keeps-inventory-after-death
  (reset-state!)
  (dosync
   (alter g/game-state update-in [:players "p1"] merge
          {:x 8 :y 9 :hp 0 :inventory ["pistol" "ammo" "core"]}))

  (let [result (g/handle-player-death "p1")
        player (g/get-player-pos "p1")]
    (is (= {:x 1 :y 1 :hp 10 :inventory ["pistol" "ammo" "core"]} player))
    (is (empty? (:items @g/game-state)))
    (is (re-find #"Инвентарь сохранён" (:line (first (:deliveries result)))))))

(deftest test-attacking-defeated-enemy-returns-error
  (reset-state!)
  (dosync
   (alter g/game-state assoc :enemies {})
   (alter g/game-state assoc-in [:players "p1" :inventory] ["pistol" "ammo"]))

  (let [result (g/handle-command "p1" "ударь core_guard")]
    (is (= "ответ|ошибка|Враг не найден или уже побеждён"
           (:line (first (:deliveries result)))))
    (is (= ["pistol" "ammo"] (get-in @g/game-state [:players "p1" :inventory])))))

(deftest test-death-message-identifies-attacker-and-position
  (reset-state!)
  (dosync (alter g/game-state assoc-in [:players "p1" :hp] 1))

  (let [result (g/handle-command "p1" "w")
        line (some #(when (re-find #"Вас убил" (:line %)) (:line %))
                   (:deliveries result))]
    (is (re-find #"guard.*\(1,2\)" line))
    (is (re-find #"\(1,1\)" line))
    (is (= 10 (get-in @g/game-state [:players "p1" :hp])))
    (is (nil? (get-in @g/game-state [:players "p1" :death-cause])))))

(deftest test-kill-message-includes-enemy-position
  (reset-state!)
  (dosync
   (alter g/game-state assoc-in [:players "p1" :inventory] ["pistol" "ammo"])
   (alter g/game-state assoc-in [:enemies "guard" :hp] 3))

  (let [result (g/attack-enemy "p1" "guard")
        line (:line (first (:deliveries result)))]
    (is (re-find #"guard убит с помощью пистолет на клетке \(1,2\)" line))))

(deftest test-second-player-starting-equipment
  (dosync (ref-set g/game-state initial-game-state))
  (dosync
   (alter g/game-state assoc-in [:players "p2"]
          {:x 4 :y 3 :hp 10 :inventory [] :name "Игрок 2" :is-chatting false}))

  (g/pickup-item "p2" "pistol")
  (g/pickup-item "p2" "ammo")

  (is (some #{"pistol"} (get-in @g/game-state [:players "p2" :inventory])))
  (is (= 6 (count (filter #{"ammo"} (get-in @g/game-state [:players "p2" :inventory]))))))

(deftest test-fuses-can-be-collected-and-activate-both-stations
  (dosync (ref-set g/game-state initial-game-state))
  (dosync
   (alter g/game-state assoc-in [:players "p1"]
          {:x 5 :y 5 :hp 10 :inventory ["pistol" "ammo" "ammo"]
           :name "Игрок" :is-chatting false})
   (alter g/game-state assoc-in [:enemies "north_guard" :hp] 3))

  (g/attack-enemy "p1" "north_guard")
  (g/attack-enemy "p1" "north_guard")
  (is (= 2 (count (filter #(= "fuse" (:type %)) (:items @g/game-state)))))

  (dosync (alter g/game-state update-in [:players "p1"] merge {:x 3 :y 10}))
  (g/handle-command "p1" "подними предохранитель")
  (dosync (alter g/game-state update-in [:players "p1"] merge {:x 5 :y 6}))
  (g/handle-command "p1" "подними предохранитель")
  (is (= 2 (count (filter #{"fuse"} (get-in @g/game-state [:players "p1" :inventory])))))

  (dosync (alter g/game-state update-in [:players "p1"] merge {:x 6 :y 17}))
  (let [result (g/activate-station "p1" "A")]
    (is (= "ответ|ок|Подстанция включена!" (:line (first (:deliveries result)))))
    (is (= #{"A"} (get-in @g/game-state [:quest :stations]))))
  (dosync (alter g/game-state update-in [:players "p1"] merge {:x 24 :y 17}))
  (let [result (g/activate-station "p1" "B")]
    (is (= "ответ|ок|Подстанция включена!" (:line (first (:deliveries result)))))
    (is (= #{"A" "B"} (get-in @g/game-state [:quest :stations]))))
  (is (false? (g/is-blocked? 15 17))))

(deftest test-enemy-proximity-alert-once-per-entry
  (reset-state!)
  (dosync
   (alter g/game-state assoc-in [:enemies "guard" :x] 5)
   (alter g/game-state assoc-in [:enemies "guard" :y] 1))

  (let [first-action (g/handle-command "p1" "d")
        first-lines (map :line (:deliveries first-action))]
    (is (some #(re-find #"guard.*\(4,1\)" %) first-lines)))

  (let [while-visible (g/handle-command "p1" "d")]
    (is (not-any? #(re-find #"guard.*\(4,1\)" (:line %))
                  (:deliveries while-visible))))

  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 1 :y 8}))
  (is (empty? (g/enemy-proximity-deliveries)))

  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 1 :y 1}))
  (let [reentry (g/enemy-proximity-deliveries)]
    (is (= 1 (count reentry)))
    (is (re-find #"guard.*\(4,1\)" (:line (first reentry))))))

(deftest test-enemy-location-is-reported-and-does-not-overlap-player
  (reset-state!)
  (dosync
   (alter g/game-state update-in [:players "p1"] merge
          {:x 4 :y 11 :inventory ["pistol" "ammo" "ammo"] :visible-enemies #{}})
   (alter g/game-state update-in [:enemies "guard"] merge
          {:x 6 :y 12 :hp 6}))

  (let [approach (g/handle-command "p1" "d")
        enemy (get-in @g/game-state [:enemies "guard"])
        alert (some #(when (re-find #"Враг рядом: guard" (:line %)) (:line %))
                    (:deliveries approach))]
    (is (= {:x 5 :y 12} (select-keys enemy [:x :y])))
    (is (not= (select-keys (g/get-player-pos "p1") [:x :y])
              (select-keys enemy [:x :y])))
    (is (re-find #"guard на клетке \(5,12\)" alert)))

  (let [hit (g/handle-command "p1" "ударь guard")
        hit-line (:line (first (:deliveries hit)))]
    (is (re-find #"Враг guard на клетке \(5,12\)" hit-line)))

  (let [kill (g/handle-command "p1" "ударь guard")
        kill-line (:line (first (:deliveries kill)))]
    (is (re-find #"guard убит с помощью пистолет на клетке \(5,12\)" kill-line))
    (is (= {:x 5 :y 11} (select-keys (g/get-player-pos "p1") [:x :y])))))

(deftest test-wall-proximity-alert-once-per-entry
  (reset-state!)
  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 7 :y 4}))

  (let [approach (g/handle-command "p1" "d")]
    (is (some #(re-find #"\(9,4\)" (:line %)) (:deliveries approach))))

  (is (empty? (g/wall-proximity-deliveries)))

  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 7 :y 4}))
  (is (empty? (g/wall-proximity-deliveries)))

  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 8 :y 4}))
  (let [reentry (g/wall-proximity-deliveries)]
    (is (= 1 (count reentry)))
    (is (re-find #"\(9,4\)" (:line (first reentry))))))

(deftest test-transfer-ammo-count-and-validation
  (reset-state!)
  (dosync
   (alter g/game-state update-in [:players "p1"] merge
          {:x 5 :y 5 :inventory ["ammo" "ammo" "ammo" "ammo"]})
   (alter g/game-state assoc-in [:players "p2"]
          {:x 5 :y 6 :hp 10 :inventory [] :name "Игрок 2" :is-chatting false}))

  (g/handle-command "p1" "передай патроны 3 p2")
  (is (= ["ammo"] (get-in @g/game-state [:players "p1" :inventory])))
  (is (= ["ammo" "ammo" "ammo"] (get-in @g/game-state [:players "p2" :inventory])))

  (let [insufficient (g/handle-command "p1" "передай патроны 2 p2")
        malformed (g/handle-command "p1" "передай патроны nope p2")]
    (is (re-find #"недостаточно" (:line (first (:deliveries insufficient)))))
    (is (re-find #"Формат" (:line (first (:deliveries malformed)))))
    (is (= ["ammo"] (get-in @g/game-state [:players "p1" :inventory])))
    (is (= ["ammo" "ammo" "ammo"] (get-in @g/game-state [:players "p2" :inventory])))))

(deftest test-transfer-russian-item-name
  (reset-state!)
  (dosync
   (alter g/game-state update-in [:players "p1"] merge
          {:x 5 :y 5 :inventory ["pistol"]})
   (alter g/game-state assoc-in [:players "p2"]
          {:x 5 :y 6 :hp 10 :inventory [] :name "Игрок 2" :is-chatting false}))

  (g/handle-command "p1" "передай пистолет p2")
  (is (empty? (get-in @g/game-state [:players "p1" :inventory])))
  (is (= ["pistol"] (get-in @g/game-state [:players "p2" :inventory]))))

;; 3. Тест квеста (Дверь)
(deftest test-quest-door
  (reset-state!)
  (testing "Дверь заблокирована без подстанций"
    (is (true? (g/is-blocked? 15 17))))
  (testing "Дверь открывается после двух подстанций"
    (dosync (alter g/game-state assoc-in [:quest :stations] #{"A" "B"}))
    (is (false? (g/is-blocked? 15 17)))))

(deftest test-beacon-requires-core-and-correct-location
  (reset-state!)
  (let [without-core (g/activate-beacon "p1")]
    (is (re-find #"у маяка или у вас нет ядра" (:line (first (:deliveries without-core)))))
    (is (not (:game-over @g/game-state))))

  (dosync
   (alter g/game-state assoc-in [:players "p1" :inventory] ["core"]))
  (let [with-core-in-camp (g/activate-beacon "p1")]
    (is (re-find #"у маяка или у вас нет ядра" (:line (first (:deliveries with-core-in-camp)))))
    (is (not (:game-over @g/game-state))))

  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 27 :y 27}))
  (let [result (g/activate-beacon "p1")]
    (is (= "событие|миссия_завершена" (:line (first (:deliveries result)))))
    (is (:game-over @g/game-state))
    (is (= :completed (:mission-status @g/game-state)))
    (is (empty? (get-in @g/game-state [:players "p1" :inventory])))))

(deftest test-solo-boss-defeat-and-core-pickup
  (dosync (ref-set g/game-state initial-game-state))
  (dosync
   (alter g/game-state assoc-in [:players "p1"]
          {:x 3 :y 3 :hp 10 :inventory [] :name "Игрок" :is-chatting false}))

  (g/pickup-item "p1" "pistol")
  (g/pickup-item "p1" "ammo")
  (is (= 6 (count (filter #{"ammo"} (get-in @g/game-state [:players "p1" :inventory])))))

  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 15 :y 18}))
  (dotimes [_ 4]
    (g/handle-command "p1" "ударь core_guard"))
  (is (nil? (get-in @g/game-state [:enemies "core_guard"])))
  (is (pos? (get-in @g/game-state [:players "p1" :hp])))

  (g/move-player "p1" "south")
  (g/pickup-item "p1" "core")
  (is (some #{"core"} (get-in @g/game-state [:players "p1" :inventory])))

  (dosync
   (alter g/game-state update-in [:players "p1"] merge {:x 27 :y 27}))
  (g/handle-command "p1" "активируй маяк")
  (is (:game-over @g/game-state)))
