(ns expedition.game
  (:require [clojure.string :as str]))

;; ==========================================
;; 1. ГЛОБАЛЬНОЕ СОСТОЯНИЕ (STM)
;; ==========================================
(def game-state
  (ref {:map {}
        :players {} 
        :enemies {"north_guard" {:x 5 :y 6 :hp 6 :dmg 1 :type "normal"}
                  "east_guard"  {:x 24 :y 8 :hp 6 :dmg 1 :type "normal"}
                  "core_guard"  {:x 15 :y 19 :hp 18 :dmg 3 :type "boss" :last-target nil}}
        :items [{:type "pistol" :x 3 :y 3}
                {:type "ammo" :x 3 :y 3 :count 6}
                {:type "rifle" :x 22 :y 4}
                {:type "ammo" :x 22 :y 4 :count 6}
                {:type "shotgun" :x 8 :y 17}
                {:type "ammo" :x 8 :y 17 :count 6}
                {:type "smg" :x 22 :y 17}
                {:type "ammo" :x 22 :y 17 :count 8}
                {:type "medkit" :x 3 :y 17}
                {:type "medkit" :x 26 :y 17}]
        :quest {:stations #{}}
        :game-over false
        :mission-status :ongoing}))

(defn get-all-players []
  (vec (keys (:players @game-state))))

;; ==========================================
;; 2. ВСПОМОГАТЕЛЬНЫЕ ФУНКЦИИ
;; ==========================================
(defn get-player-pos [player-id] 
  (let [p (get-in @game-state [:players player-id])]
    (when p (select-keys p [:x :y :hp :inventory]))))

(defn is-wall? [x y] (or (<= x 0) (>= x 29) (<= y 0) (>= y 29)))
(defn is-internal-wall? [x y]
  (cond
    (= x 9) (and (>= y 2) (<= y 12) (not (= y 5)))
    (= x 20) (and (>= y 2) (<= y 12) (not (= y 8)))
    (= y 13) (and (>= x 1) (<= x 28) (not (or (= x 4) (= x 14) (= x 25))))
    (= y 22) (and (>= x 1) (<= x 28) (not (or (= x 7) (= x 15) (= x 27))))
    :else false))

(defn is-blocked? [x y]
  (let [stations (:stations (:quest @game-state))]
    (or (is-wall? x y) 
        (is-internal-wall? x y)
        (and (= [x y] [15 17]) (< (count stations) 2)))))

(defn in-vision? [x1 y1 x2 y2] (<= (+ (Math/abs (- x1 x2)) (Math/abs (- y1 y2))) 4))
(defn get-distance [x1 y1 x2 y2] (+ (Math/abs (- x1 x2)) (Math/abs (- y1 y2))))

;; ==========================================
;; 3. ОБЗОР (ТУМАН ВОЙНЫ)
;; ==========================================
(defn format-vision-cell [x y]
  (if (is-blocked? x y)
    (str "видимая_клетка|" x "|" y "|стена|стена")
    (str "видимая_клетка|" x "|" y "|проходима|луг")))

(defn format-vision [player-id]
  (let [player-pos (get-player-pos player-id)
        x (:x player-pos) y (:y player-pos)
        cells (for [dx (range -4 5) dy (range -4 5)
                    :when (and (<= 0 (+ x dx) 29) (<= 0 (+ y dy) 29) (in-vision? x y (+ x dx) (+ y dy)))]
                (format-vision-cell (+ x dx) (+ y dy)))]
    (str "обзор|начало\n" (clojure.string/join "\n" cells) "\nобзор|конец")))

;; ==========================================
;; 4. БОЙ
;; ==========================================
(defn attack-enemy [player-id enemy-id]
  (let [p-pos (get-player-pos player-id)
        e-pos (get-in @game-state [:enemies enemy-id])
        dist (get-distance (:x p-pos) (:y p-pos) (:x e-pos) (:y e-pos))
        inventory (get-in @game-state [:players player-id :inventory])
        ammo-count (count (filter #{"ammo"} inventory))
        weapon (cond
                 (some #{"shotgun"} inventory) {:name "дробовик" :dmg 5 :range 2}
                 (some #{"rifle"} inventory)   {:name "винтовка" :dmg 4 :range 4}
                 (some #{"pistol"} inventory)  {:name "пистолет" :dmg 3 :range 3}
                 (some #{"smg"} inventory)     {:name "автомат" :dmg 2 :range 4}
                 :else {:name "кулаки" :dmg 1 :range 1})]
    (let [can-shoot? (and (not= (:name weapon) "кулаки") (> ammo-count 0))
          final-weapon (if can-shoot? weapon {:name "кулаки" :dmg 1 :range 1})]
      (if (> dist (:range final-weapon))
        {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Слишком далеко"}]}
        (dosync
         (when can-shoot?
           (alter game-state update-in [:players player-id :inventory] 
                  (fn [inv] (let [idx (.indexOf inv "ammo")] (vec (concat (subvec inv 0 idx) (subvec inv (inc idx))))))))
         (alter game-state update-in [:enemies enemy-id :hp] - (:dmg final-weapon))
         (let [new-hp (get-in @game-state [:enemies enemy-id :hp])]
           (if (<= new-hp 0)
             (do
               (alter game-state update :enemies dissoc enemy-id)
               (let [ammo-drop (if (= enemy-id "core_guard") 10 4)]
                 (alter game-state update :items conj {:type "ammo" :x (:x e-pos) :y (:y e-pos) :count ammo-drop}))
               (when (or (= enemy-id "north_guard") (= enemy-id "east_guard"))
                 (alter game-state update :items conj {:type "fuse" :x (:x e-pos) :y (:y e-pos)}))
               (when (= enemy-id "core_guard")
                 (alter game-state update :items conj {:type "core" :x (:x e-pos) :y (:y e-pos)}))
               {:deliveries [{:recipients [player-id] :line (str "ответ|ок|Враг убит с помощью " (:name final-weapon))}
                             {:recipients (get-all-players) :line (str "событие|враг_побеждён|" enemy-id "|" (:x e-pos) "|" (:y e-pos))}]})
             {:deliveries [{:recipients [player-id] :line (str "ответ|ок|Вы нанесли " (:dmg final-weapon) " урона с помощью " (:name final-weapon))}]})))))))

(defn handle-player-death [player-id]
  (dosync
   (let [p-pos (get-player-pos player-id) x (:x p-pos) y (:y p-pos)
         inv (get-in @game-state [:players player-id :inventory])]
     (doseq [item inv] (alter game-state update :items conj {:type item :x x :y y}))
     (alter game-state assoc-in [:players player-id] {:x 1 :y 1 :hp 10 :inventory [] :name (get-in @game-state [:players player-id :name]) :is-chatting false})
     {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Вы погибли и возродились в лагере!"}
                   {:recipients (get-all-players) :line (str "событие|возрождение|" player-id "|1|1|10")}]})))

;; ИИ ВРАГОВ (с сообщениями об атаке и критическом здоровье)
(defn move-enemies [acting-player-id]
  (dosync
    (let [state @game-state
          enemies (:enemies state)
          players (:players state)
          [new-enemies new-players msgs]
          (reduce
            (fn [[enemies players msgs] [eid e-pos]]
              (let [ex (:x e-pos) ey (:y e-pos)
                    e-type (:type e-pos)
                    dmg (get e-pos :dmg 1)
                    visible-targets (filter (fn [[pid p-pos]] 
                                              (<= (get-distance ex ey (:x p-pos) (:y p-pos)) 4)) 
                                            players)]
                (if (empty? visible-targets)
                  [enemies players msgs]
                  (if (= e-type "boss")
                    (let [sorted (sort-by first visible-targets)
                          last-t (:last-target e-pos)
                          next-t (if last-t
                                   (or (first (filter #(> (compare (first %) last-t) 0) sorted))
                                       (first sorted))
                                   (first sorted))
                          target-id (key next-t)
                          target-pos (val next-t)
                          dist (get-distance ex ey (:x target-pos) (:y target-pos))]
                      (if (= dist 1)
                        (let [new-hp (- (get-in players [target-id :hp]) dmg)
                              new-players (assoc-in players [target-id :hp] new-hp)
                              msg (str "событие|игрок_атакован|" target-id "|core_guard|" dmg "|" new-hp)
                              crit (when (and (<= new-hp 3) (> new-hp 0))
                                     {:recipients [target-id]
                                      :line "ответ|ошибка|Критическое здоровье! Используйте аптечку или бегите в лагерь."})
                              msgs' (conj msgs {:recipients (vec (keys players)) :line msg})]
                          (if crit (conj msgs' crit) msgs'))
                        (let [nx (cond (< ex (:x target-pos)) (inc ex) (> ex (:x target-pos)) (dec ex) :else ex)
                              ny (cond (< ey (:y target-pos)) (inc ey) (> ey (:y target-pos)) (dec ey) :else ey)]
                          (if-not (is-blocked? nx ny)
                            [(assoc-in enemies [eid] (assoc e-pos :x nx :y ny :last-target target-id)) players msgs]
                            [enemies players msgs]))))
                    (let [closest (first (sort-by #(get-distance ex ey (:x (val %)) (:y (val %))) visible-targets))
                          target-id (key closest)
                          target-pos (val closest)
                          dist (get-distance ex ey (:x target-pos) (:y target-pos))]
                      (if (= dist 1)
                        (let [new-hp (- (get-in players [target-id :hp]) dmg)
                              new-players (assoc-in players [target-id :hp] new-hp)
                              msg (str "событие|игрок_атанован|" target-id "|" eid "|" dmg "|" new-hp)
                              crit (when (and (<= new-hp 3) (> new-hp 0))
                                     {:recipients [target-id]
                                      :line "ответ|ошибка|Критическое здоровье! Используйте аптечку или бегите в лагерь."})
                              msgs' (conj msgs {:recipients (vec (keys players)) :line msg})]
                          (if crit (conj msgs' crit) msgs'))
                        (let [nx (cond (< ex (:x target-pos)) (inc ex) (> ex (:x target-pos)) (dec ex) :else ex)
                              ny (cond (< ey (:y target-pos)) (inc ey) (> ey (:y target-pos)) (dec ey) :else ey)]
                          (if-not (is-blocked? nx ny)
                            [(assoc-in enemies [eid] (assoc e-pos :x nx :y ny)) players msgs]
                            [enemies players msgs]))))))))
            [enemies players []]
            enemies)]
      (alter game-state assoc :enemies new-enemies :players new-players)
      msgs)))

;; ==========================================
;; 5. ДВИЖЕНИЕ И ВЗАИМОДЕЙСТВИЕ
;; ==========================================
(defn move-player [player-id direction]
  (dosync
   (let [current-pos (get-player-pos player-id) x (:x current-pos) y (:y current-pos)
         new-pos (case direction
                   "north" {:x x :y (dec y)} "south" {:x x :y (inc y)}
                   "west"  {:x (dec x) :y y} "east"  {:x (inc x) :y y} current-pos)]
     (if (is-blocked? (:x new-pos) (:y new-pos))
       {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Там стена, нельзя пройти!"}]}
       (do
         (alter game-state update-in [:players player-id] merge new-pos)
         (let [v-lines (clojure.string/split-lines (format-vision player-id))
               v-dels (map (fn [l] {:recipients [player-id] :line l}) v-lines)]
           {:deliveries (vec (concat 
                              [{:recipients [player-id] :line (str "ответ|ок|Вы переместились на " (:x new-pos) "," (:y new-pos))}] 
                              v-dels
                              [{:recipients (get-all-players) :line (str "событие|движение|" player-id "|" (:x new-pos) "|" (:y new-pos))}]))}))))))

(defn pickup-item [player-id item-type]
  (let [p-pos (get-player-pos player-id) x (:x p-pos) y (:y p-pos) items (:items @game-state)
        item (first (filter #(and (= (:type %) item-type) (= (:x %) x) (= (:y %) y)) items))
        cnt (get item :count 1)]
    (if item
      (do 
        (dosync 
         (alter game-state update :items (fn [lst] (remove #(= % item) lst)))
         (if (= item-type "ammo")
           (alter game-state update-in [:players player-id :inventory] 
                  (fn [inv] (vec (concat inv (repeat cnt "ammo")))))
           (alter game-state update-in [:players player-id :inventory] (fnil conj []) item-type)))
        {:deliveries [{:recipients [player-id] :line (str "ответ|ок|Вы подобрали " item-type " x" cnt)}
                      {:recipients (get-all-players) :line (str "событие|предмет_поднят|" player-id "|" item-type "|" x "|" y)}]})
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Здесь нет такого предмета"}]})))

(defn remove-n-ammo [inv n]
  (loop [i inv n n acc []]
    (if (empty? i)
      acc
      (if (and (= (first i) "ammo") (> n 0))
        (recur (rest i) (dec n) acc)
        (recur (rest i) n (conj acc (first i)))))))

(defn transfer-ammo [player-id cnt target-id]
  (let [p-pos (get-player-pos player-id) t-pos (get-player-pos target-id)
        inv (get-in @game-state [:players player-id :inventory])
        ammo-cnt (count (filter #{"ammo"} inv))]
    (cond
      (nil? t-pos) {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Игрок не найден"}]}
      :else
      (let [dist (get-distance (:x p-pos) (:y p-pos) (:x t-pos) (:y t-pos))]
        (cond
          (> dist 1) {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Игрок слишком далеко"}]}
          (< ammo-cnt cnt) {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Недостаточно патронов"}]}
          :else
          (do
            (dosync
             (alter game-state update-in [:players player-id :inventory] 
                    (fn [i] (remove-n-ammo i cnt)))
             (alter game-state update-in [:players target-id :inventory] 
                    (fn [i] (vec (concat i (repeat cnt "ammo"))))))
            {:deliveries [{:recipients [player-id] :line (str "ответ|ок|Вы передали " cnt " патронов")}
                          {:recipients [target-id] :line (str "ответ|ок|Вы получили " cnt " патронов")}]}))))))

(defn transfer-item [player-id item target-id]
  (let [p-pos (get-player-pos player-id) t-pos (get-player-pos target-id)
        inv (get-in @game-state [:players player-id :inventory])
        item-eng (cond
                   (= item "пистолет") "pistol"
                   (= item "винтовка") "rifle"
                   (= item "дробовик") "shotgun"
                   (= item "автомат") "smg"
                   (= item "патроны") "ammo"
                   (= item "аптечка") "medkit"
                   (= item "предохранитель") "fuse"
                   (= item "ядро") "core"
                   :else item)]
    (cond
      (nil? t-pos) {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Игрок не найден"}]}
      :else
      (let [dist (get-distance (:x p-pos) (:y p-pos) (:x t-pos) (:y t-pos))]
        (cond
          (> dist 1) {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Игрок слишком далеко"}]}
          (not (some #{item-eng} inv)) {:deliveries [{:recipients [player-id] :line "ответ|ошибка|У вас нет этого предмета"}]}
          :else
          (do
            (dosync
             (alter game-state update-in [:players player-id :inventory] 
                    (fn [i] (let [idx (.indexOf i item-eng)] (vec (concat (subvec i 0 idx) (subvec i (inc idx)))))))
             (alter game-state update-in [:players target-id :inventory] (fnil conj []) item-eng))
            {:deliveries [{:recipients [player-id] :line (str "ответ|ок|Вы передали " item)}
                          {:recipients [target-id] :line (str "ответ|ок|Вы получили " item)}]}))))))

(defn greet-player [player-id target-id]
  (let [p-pos (get-player-pos player-id) t-pos (get-player-pos target-id)]
    (if (nil? t-pos)
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Игрок не найден"}]}
      (let [dist (get-distance (:x p-pos) (:y p-pos) (:x t-pos) (:y t-pos))]
        (if (<= dist 4)
          {:deliveries [{:recipients [player-id target-id] :line (str "событие|приветствие|" player-id "|" target-id)}]}
          {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Игрок слишком далеко"}]})))))

(defn activate-station [player-id station-id]
  (let [p-pos (get-player-pos player-id) x (:x p-pos) y (:y p-pos)
        inv (get-in @game-state [:players player-id :inventory]) has-fuse? (some #{"fuse"} inv)]
    (if (or (and (= x 6) (= y 17)) (and (= x 24) (= y 17)))
      (if has-fuse?
        (do (dosync (alter game-state update-in [:quest :stations] conj station-id)
                    (alter game-state update-in [:players player-id :inventory] (fn [inv] (remove #{"fuse"} inv))))
            {:deliveries [{:recipients [player-id] :line "ответ|ок|Подстанция включена!"}
                          {:recipients (get-all-players) :line (str "событие|подстанция_включена|" station-id)}]})
        {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Нет предохранителя"}]})
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Вы не на подстанции"}]})))

(defn activate-beacon [player-id]
  (dosync (alter game-state assoc :game-over true))
  {:deliveries [{:recipients (get-all-players) :line "событие|миссия_завершена"}]})

;; ==========================================
;; 6. ОБРАБОТКА КОМАНД
;; ==========================================
(defn parse-command [raw-line] (str/trim raw-line))

(defn handle-command [player-id raw-line]
  (let [cmd (parse-command raw-line)
        is-chatting? (get-in @game-state [:players player-id :is-chatting])
        is-game-over? (or (:game-over @game-state) (= (:mission-status @game-state) :completed))]
    
    (if (and is-game-over? (not= cmd "t") (not is-chatting?))
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Игра окончена"}]}
      
      (if is-chatting?
        (do
          (dosync (alter game-state assoc-in [:players player-id :is-chatting] false))
          (if (or (str/blank? cmd) (str/includes? cmd "|") (> (count cmd) 200))
            {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Неверный формат чата."}]}
            (let [p-name (get-in @game-state [:players player-id :name])]
              {:deliveries [{:recipients (get-all-players) :line (str "чат|" player-id "|" p-name "|" cmd)}]})))
        
        (let [result (cond
                       (= cmd "t") 
                       (do (dosync (alter game-state assoc-in [:players player-id :is-chatting] true))
                           {:deliveries [{:recipients [player-id] :line "чат|введите сообщение"}]})

                       (str/starts-with? cmd "ударь ") (attack-enemy player-id (str/trim (subs cmd 6)))
                       (= cmd "w") (move-player player-id "north") 
                       (= cmd "s") (move-player player-id "south")
                       (= cmd "a") (move-player player-id "west")  
                       (= cmd "d") (move-player player-id "east")
                       
                       (str/starts-with? cmd "передай патроны ") 
                       (let [parts (str/split cmd #" ")]
                         (transfer-ammo player-id (Integer/parseInt (nth parts 2)) (nth parts 3)))
                       
                       (str/starts-with? cmd "передай ") 
                       (let [parts (str/split cmd #" ")] (transfer-item player-id (nth parts 1) (nth parts 2)))
                       
                       (str/starts-with? cmd "привет ") 
                       (greet-player player-id (str/trim (subs cmd 7)))

                       (= cmd "установи предохранитель") 
                       (let [x (:x (get-player-pos player-id))] (if (= x 6) (activate-station player-id "A") (activate-station player-id "B")))
                       
                       (= cmd "подними патроны") (pickup-item player-id "ammo")
                       (= cmd "подними пистолет") (pickup-item player-id "pistol")
                       (= cmd "подними винтовку") (pickup-item player-id "rifle")
                       (= cmd "подними дробовик") (pickup-item player-id "shotgun")
                       (= cmd "подними автомат") (pickup-item player-id "smg")
                       (= cmd "подними ядро") (pickup-item player-id "core")
                       (= cmd "подними аптечку") (pickup-item player-id "medkit")
                       (= cmd "подними предохранитель") (pickup-item player-id "fuse")
                       
                       (= cmd "используй аптечку")
                       (let [inv (get-in @game-state [:players player-id :inventory])
                             has-med? (some #{"medkit"} inv)
                             hp (get-in @game-state [:players player-id :hp])]
                         (if (and has-med? (< hp 10))
                           (do
                             (dosync
                              (alter game-state update-in [:players player-id :inventory] 
                                     (fn [i] (let [idx (.indexOf i "medkit")] (vec (concat (subvec i 0 idx) (subvec i (inc idx)))))))
                              (alter game-state update-in [:players player-id :hp] #(min 10 (+ % 5))))
                             {:deliveries [{:recipients [player-id] :line "ответ|ок|Вы использовали аптечку (+5 HP)"}]})
                           {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Нет аптечки или полное здоровье"}]}))

                       (= cmd "активируй маяк") (activate-beacon player-id)
                       :else {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Неизвестная команда"}]})]
          
          (let [enemy-msgs (move-enemies player-id)
                base-dels (:deliveries result)
                all-dels (vec (concat base-dels enemy-msgs))]
            (if (<= (get-in @game-state [:players player-id :hp]) 0)
              (let [death-dels (:deliveries (handle-player-death player-id))]
                {:deliveries (vec (concat all-dels death-dels))})
              {:deliveries all-dels})))))))

;; ==========================================
;; 7. ЖИЗНЕННЫЙ ЦИКЛ ИГРОКА
;; ==========================================
(defn join-player [name]
  (let [current-players (:players @game-state)
        player-id (str "player-" (rand-int 1000))
        is-game-over? (or (:game-over @game-state) (= (:mission-status @game-state) :completed))]
    (cond
      is-game-over? {:error-line "ошибка|Миссия завершена"}
      (some #(= (:name (val %)) name) current-players) {:error-line "ошибка|Имя уже занято"}
      (>= (count current-players) 4) {:error-line "ошибка|Лимит игроков достигнут"}
      :else
      (do
        (dosync (alter game-state assoc-in [:players player-id] {:x 1 :y 1 :hp 10 :inventory [] :name name :is-chatting false}))
        (let [v-lines (clojure.string/split-lines (format-vision player-id))
              v-dels (map (fn [l] {:recipients [player-id] :line l}) v-lines)]
          {:player-id player-id
           :deliveries (vec (concat 
                              [{:recipients [player-id] :line (str "привет|" player-id "|" name)}] 
                              v-dels
                              [{:recipients (get-all-players) :line (str "событие|игрок_подключился|" player-id "|" name "|1|1")}]))})))))

(defn leave-player [player-id]
  (dosync (alter game-state update :players dissoc player-id))
  {:deliveries [{:recipients (get-all-players) :line (str "событие|игрок_отключился|" player-id)}]})