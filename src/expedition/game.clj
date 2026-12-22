(ns expedition.game
  (:require [clojure.string :as str]))

;; ==========================================
;; 1. ГЛОБАЛЬНОЕ СОСТОЯНИЕ (STM)
;; ==========================================
;; Ref содержит авторитетное состояние мира; все изменения выполняются в dosync.
(def game-state
  (ref {:map {}
        :players {}
        :enemies {"north_guard" {:x 5 :y 6 :hp 6 :dmg 1 :type "normal"}
                  "core_guard" {:x 15 :y 19 :hp 12 :dmg 1 :type "boss" :last-target nil}}
        :items [{:type "pistol" :x 3 :y 3}
                {:type "ammo" :x 3 :y 3 :count 6}
                {:type "pistol" :x 4 :y 3}
                {:type "ammo" :x 4 :y 3 :count 6}
                {:type "fuse" :x 3 :y 10}
                {:type "medkit" :x 3 :y 17}
                {:type "medkit" :x 26 :y 17}]
        :quest {:stations #{}}
        :game-over false
        :mission-status :ongoing}))

(defn get-all-players []
  (vec (keys (:players @game-state))))

;; ==========================================
;; 2. ВСПОМОГАТЕЛЬНЫЕ ФУНКЦИИ И ГЕОМЕТРИЯ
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
;; 3. ФОРМИРОВАНИЕ ОБЗОРА (ТУМАН ВОЙНЫ)
;; ==========================================
(defn format-vision-cell [x y]
  (if (is-blocked? x y)
    (str "видимая_клетка|" x "|" y "|стена|стена")
    (str "видимая_клетка|" x "|" y "|проходима|луг")))

(defn- format-visible-entities [player-id]
  (let [player (get-in @game-state [:players player-id])
        px (:x player)
        py (:y player)
        visible? (fn [entity]
                   (in-vision? px py (:x entity) (:y entity)))
        enemies (for [[enemy-id enemy] (sort-by key (:enemies @game-state))
                      :when (visible? enemy)]
                  (str "видимый_враг|" enemy-id "|" (:x enemy) "|"
                       (:y enemy) "|" (:hp enemy)))
        items (for [item (:items @game-state)
                    :when (visible? item)]
                (str "видимый_предмет|" (:type item) "|" (:x item) "|"
                     (:y item)
                     (when (and (= "ammo" (:type item)) (:count item))
                       (str "|" (:count item)))))]
    (concat enemies items)))

(defn format-vision [player-id]
  (let [player-pos (get-player-pos player-id)
        x (:x player-pos) y (:y player-pos)
        cells (for [dx (range -4 5) dy (range -4 5)
                    :when (and (<= 0 (+ x dx) 29) (<= 0 (+ y dy) 29) (in-vision? x y (+ x dx) (+ y dy)))]
                (format-vision-cell (+ x dx) (+ y dy)))
        visible-entities (format-visible-entities player-id)]
    (str "обзор|начало\n"
         (clojure.string/join "\n" (concat cells visible-entities))
         "\nобзор|конец")))

;; ==========================================
;; 4. БОЙ, СМЕРТЬ И ИИ ВРАГОВ
;; ==========================================
(defn- weapon-for [inventory]
  (cond
    (some #{"shotgun"} inventory) {:name "дробовик" :dmg 5 :range 2}
    (some #{"rifle"} inventory)   {:name "винтовка" :dmg 4 :range 4}
    (some #{"pistol"} inventory)  {:name "пистолет" :dmg 3 :range 3}
    (some #{"smg"} inventory)     {:name "автомат" :dmg 2 :range 4}
    :else {:name "кулаки" :dmg 1 :range 1}))

(defn- consume-ammo! [player-id]
  (alter game-state update-in [:players player-id :inventory]
         (fn [inventory]
           (let [index (.indexOf inventory "ammo")]
             (vec (concat (subvec inventory 0 index)
                          (subvec inventory (inc index))))))))

(defn attack-enemy [player-id enemy-id]
  (dosync
   (let [p-pos (get-player-pos player-id)
         e-pos (get-in @game-state [:enemies enemy-id])
         dist (when e-pos
                (get-distance (:x p-pos) (:y p-pos) (:x e-pos) (:y e-pos)))
         inventory (get-in @game-state [:players player-id :inventory])
         ammo-count (count (filter #{"ammo"} inventory))
         weapon (weapon-for inventory)
         can-shoot? (and (not= (:name weapon) "кулаки") (> ammo-count 0))
         final-weapon (if can-shoot? weapon {:name "кулаки" :dmg 1 :range 1})]
     (cond
       (nil? e-pos)
       {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Враг не найден или уже побеждён"}]}

       (> dist (:range final-weapon))
       {:deliveries [{:recipients [player-id]
                      :line (str "ответ|ошибка|Слишком далеко до врага " enemy-id
                                 " на клетке (" (:x e-pos) "," (:y e-pos) ")")}]}

       :else
       (do
         (when can-shoot?
           (consume-ammo! player-id))
         (alter game-state update-in [:enemies enemy-id :hp] - (:dmg final-weapon))
         (let [new-hp (get-in @game-state [:enemies enemy-id :hp])]
           (if (<= new-hp 0)
             (do
               (alter game-state update :enemies dissoc enemy-id)
               (alter game-state update :items conj {:type "ammo" :x (:x e-pos) :y (:y e-pos) :count (if (= enemy-id "core_guard") 10 4)})
               (when (= enemy-id "north_guard")
                 (alter game-state update :items conj {:type "fuse" :x (:x e-pos) :y (:y e-pos)}))
               (when (= enemy-id "core_guard")
                 (alter game-state update :items conj {:type "core" :x (:x e-pos) :y (:y e-pos)}))
               {:deliveries [{:recipients [player-id] :line (str "ответ|ок|Враг " enemy-id " убит с помощью " (:name final-weapon) " на клетке (" (:x e-pos) "," (:y e-pos) ")")}
                             {:recipients (get-all-players) :line (str "событие|враг_побеждён|" enemy-id "|" (:x e-pos) "|" (:y e-pos))}]})
             {:deliveries [{:recipients [player-id]
                            :line (str "ответ|ок|Вы нанесли " (:dmg final-weapon)
                                       " урона с помощью " (:name final-weapon)
                                       ". Враг " enemy-id " на клетке ("
                                       (:x e-pos) "," (:y e-pos) ")")}]})))))))

(defn next-enemy-position [enemy-pos target-pos]
  (let [ex (:x enemy-pos)
        ey (:y enemy-pos)
        tx (:x target-pos)
        ty (:y target-pos)
        x-move (when (not= ex tx) {:x (if (< ex tx) (inc ex) (dec ex)) :y ey})
        y-move (when (not= ey ty) {:x ex :y (if (< ey ty) (inc ey) (dec ey))})
        candidates (if (>= (Math/abs (- tx ex)) (Math/abs (- ty ey)))
                     [x-move y-move]
                     [y-move x-move])]
    (first (filter #(and % (not (is-blocked? (:x %) (:y %)))) candidates))))

(defn attack-direction [player-id direction]
  (let [p-pos (get-player-pos player-id)
        px (:x p-pos) py (:y p-pos)
        enemies (:enemies @game-state)
        targets (cond
                  (= direction "север") (filter #(and (= (:x (val %)) px) (< (:y (val %)) py)) enemies)
                  (= direction "юг")    (filter #(and (= (:x (val %)) px) (> (:y (val %)) py)) enemies)
                  (= direction "запад") (filter #(and (= (:y (val %)) py) (< (:x (val %)) px)) enemies)
                  (= direction "восток")(filter #(and (= (:y (val %)) py) (> (:x (val %)) px)) enemies)
                  :else [])
        sorted (sort-by #(get-distance px py (:x (val %)) (:y (val %))) targets)
        closest (first sorted)]
    (if closest
      (attack-enemy player-id (key closest))
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|В этом направлении нет целей"}]})))

(defn handle-player-death [player-id]
  (dosync
   (let [player (get-in @game-state [:players player-id])
         death-cause (:death-cause player)
         death-message (if death-cause
                         (str "Вас убил "
                              (if (= :player (:attacker-type death-cause))
                                (str "игрок " (:attacker-name death-cause))
                                (str "враг " (:enemy-id death-cause)))
                              " на клетке (" (:enemy-x death-cause) "," (:enemy-y death-cause)
                              "). Вы погибли на клетке (" (:x player) "," (:y player)
                              "). Инвентарь сохранён.")
                         "Вы погибли и возродились в лагере! Инвентарь сохранён.")]
     (alter game-state assoc-in [:players player-id]
            (-> player
                (assoc :x 1 :y 1 :hp 10 :is-chatting false)
                (dissoc :death-cause)))
     {:deliveries [{:recipients [player-id] :line (str "ответ|ошибка|" death-message)}
                   {:recipients (get-all-players)
                    :line (str "событие|возрождение|" player-id "|1|1|10")}]})))

(defn damage-player [player-id enemy-id enemy-pos damage]
  (let [hp (get-in @game-state [:players player-id :hp])]
    (when (pos? hp)
      (when (<= (- hp damage) 0)
        (alter game-state assoc-in [:players player-id :death-cause]
               {:enemy-id enemy-id :enemy-x (:x enemy-pos) :enemy-y (:y enemy-pos)}))
      (alter game-state update-in [:players player-id :hp] - damage))))

(defn- enemy-attack-delivery [player-id enemy-id enemy-pos damage]
  (damage-player player-id enemy-id enemy-pos damage)
  {:recipients [player-id]
   :line (str "ответ|ок|Враг " enemy-id " нанёс вам " damage
              " урона. Осталось здоровья: "
              (get-in @game-state [:players player-id :hp]))})

(defn attack-player [player-id target-id]
  (let [outcome
        (dosync
         (let [attacker (get-in @game-state [:players player-id])
               target (get-in @game-state [:players target-id])
               inventory (:inventory attacker)
               ammo-count (count (filter #{"ammo"} inventory))
               weapon (weapon-for inventory)
               can-shoot? (and (not= "кулаки" (:name weapon)) (pos? ammo-count))
               final-weapon (if can-shoot? weapon {:name "кулаки" :dmg 1 :range 1})
               distance (when (and attacker target)
                          (get-distance (:x attacker) (:y attacker)
                                        (:x target) (:y target)))]
           (cond
             (nil? attacker) {:error "ответ|ошибка|Игрок не найден"}
             (nil? target) {:error "ответ|ошибка|Игрок не найден"}
             (= player-id target-id) {:error "ответ|ошибка|Нельзя атаковать себя"}
             (not (pos? (:hp target))) {:error "ответ|ошибка|Игрок уже погиб"}
             (> distance (:range final-weapon))
             {:error (str "ответ|ошибка|Слишком далеко до игрока " target-id
                          " на клетке (" (:x target) "," (:y target) ")")}
             :else
             (do
               (when can-shoot?
                 (consume-ammo! player-id))
               (alter game-state update-in [:players target-id :hp] - (:dmg final-weapon))
               (let [remaining-hp (get-in @game-state [:players target-id :hp])
                     lethal? (<= remaining-hp 0)]
                 (when lethal?
                   (alter game-state assoc-in [:players target-id :death-cause]
                          {:attacker-type :player
                           :attacker-id player-id
                           :attacker-name (:name attacker)
                           :enemy-x (:x attacker)
                           :enemy-y (:y attacker)}))
                 {:attacker-name (:name attacker)
                  :target-name (:name target)
                  :target-x (:x target)
                  :target-y (:y target)
                  :damage (:dmg final-weapon)
                  :weapon (:name final-weapon)
                  :remaining-hp remaining-hp
                  :lethal? lethal?})))))]
    (if-let [error (:error outcome)]
      {:deliveries [{:recipients [player-id] :line error}]}
      (let [{:keys [attacker-name target-name target-x target-y damage weapon
                    remaining-hp lethal?]} outcome
            attacker-line (if lethal?
                            (str "ответ|ок|Вы убили игрока " target-name
                                 " с помощью " weapon " на клетке ("
                                 target-x "," target-y ")")
                            (str "ответ|ок|Вы нанесли " damage " урона игроку "
                                 target-name " с помощью " weapon
                                 ". Осталось здоровья: " remaining-hp))
            deliveries (cond-> [{:recipients [player-id] :line attacker-line}]
                         (not lethal?)
                         (conj {:recipients [target-id]
                                :line (str "ответ|ок|Игрок " attacker-name
                                           " нанёс вам " damage " урона с помощью "
                                           weapon ". Осталось здоровья: " remaining-hp)})
                         lethal?
                         (into (:deliveries (handle-player-death target-id))))]
        {:deliveries deliveries}))))

(defn move-enemies [acting-player-id]
  (dosync
   (let [enemies (:enemies @game-state)
         players (:players @game-state)
         attack-deliveries (volatile! [])]
     (doseq [[eid e-pos] enemies]
       (let [ex (:x e-pos) ey (:y e-pos)
             e-type (:type e-pos)
             dmg (get e-pos :dmg 1)
             visible-targets (filter (fn [[pid p-pos]] 
                                       (<= (get-distance ex ey (:x p-pos) (:y p-pos)) 4)) 
                                     players)]
         (when (seq visible-targets)
           (if (= e-type "boss")
             (let [sorted-targets (sort-by first visible-targets)
                   last-target (:last-target e-pos)
                   next-target (if last-target
                                 (or (first (filter #(> (compare (first %) last-target) 0) sorted-targets)) 
                                     (first sorted-targets))
                                 (first sorted-targets))
                   target-pos (val next-target)
                   dist (get-distance ex ey (:x target-pos) (:y target-pos))]
               (if (<= dist 1)
                 (do
                   (vswap! attack-deliveries conj
                           (enemy-attack-delivery (key next-target) eid e-pos dmg))
                   (alter game-state update-in [:enemies eid :last-target] (constantly (key next-target))))
                 (when-let [next-pos (next-enemy-position e-pos target-pos)]
                   (alter game-state update-in [:enemies eid]
                          merge next-pos {:last-target (key next-target)}))))
             
             (let [closest (first (sort-by #(get-distance ex ey (:x (val %)) (:y (val %))) visible-targets))
                   target-pos (val closest)
                   dist (get-distance ex ey (:x target-pos) (:y target-pos))]
               (if (<= dist 1)
                 (vswap! attack-deliveries conj
                         (enemy-attack-delivery (key closest) eid e-pos dmg))
                 (when-let [next-pos (next-enemy-position e-pos target-pos)]
                   (alter game-state update-in [:enemies eid] merge next-pos))))))))
     @attack-deliveries)))

(defn enemy-proximity-deliveries []
  (dosync
   (let [players (:players @game-state)
         enemies (:enemies @game-state)]
     (vec
      (mapcat
       (fn [[player-id player]]
         (let [visible-enemies (into #{}
                                     (keep (fn [[enemy-id enemy-pos]]
                                             (when (in-vision? (:x player) (:y player)
                                                               (:x enemy-pos) (:y enemy-pos))
                                               enemy-id))
                                           enemies))
               previous-visible (or (:visible-enemies player) #{})
               newly-visible (sort (remove previous-visible visible-enemies))]
           (alter game-state assoc-in [:players player-id :visible-enemies] visible-enemies)
           (map (fn [enemy-id]
                  (let [enemy-pos (get enemies enemy-id)]
                    {:recipients [player-id]
                     :line (str "ответ|ок|Враг рядом: " enemy-id " на клетке ("
                                (:x enemy-pos) "," (:y enemy-pos) ")")}))
                newly-visible)))
       (sort-by key players))))))

(defn adjacent-wall-cells [x y]
  (into #{}
        (keep (fn [[dx dy]]
                (let [wall-x (+ x dx)
                      wall-y (+ y dy)]
                  (when (is-blocked? wall-x wall-y) [wall-x wall-y])))
              [[-1 0] [1 0] [0 -1] [0 1]])))

(defn wall-proximity-deliveries []
  (dosync
   (let [players (:players @game-state)]
     (vec
      (mapcat
       (fn [[player-id player]]
         (let [nearby-walls (adjacent-wall-cells (:x player) (:y player))
               previous-walls (or (:visible-walls player) #{})
               newly-visible (sort-by (juxt first second)
                                       (remove previous-walls nearby-walls))]
           (alter game-state assoc-in [:players player-id :visible-walls] nearby-walls)
           (map (fn [[x y]]
                  {:recipients [player-id]
                   :line (str "ответ|ок|Стена рядом: клетка (" x "," y ")")})
                newly-visible)))
       (sort-by key players))))))

(defn next-step-hint [player-id]
  (let [player (get-in @game-state [:players player-id])
        inventory (:inventory player)
        items (:items @game-state)
        enemies (:enemies @game-state)
        stations (get-in @game-state [:quest :stations])
        fuse-count (count (filter #{"fuse"} inventory))
        fuses-needed (max 0 (- 2 (count stations)))
        ammo-count (count (filter #{"ammo"} inventory))
        weapon? (some #{"pistol" "rifle" "shotgun" "smg"} inventory)]
    (cond
      (= :completed (:mission-status @game-state))
      "миссия пройдена."

      (not weapon?)
      (if-let [weapon (first (filter #(= "pistol" (:type %)) items))]
        (str "дойди до клетки (" (:x weapon) "," (:y weapon)
             ") и подними пистолет командой «подними пистолет».")
        "найди оружие и подбери его.")

      (zero? ammo-count)
      (if-let [ammo (first (filter #(= "ammo" (:type %)) items))]
        (str "дойди до клетки (" (:x ammo) "," (:y ammo)
             ") и подними патроны командой «подними патроны».")
        "найди патроны, чтобы использовать оружие.")

      (< fuse-count fuses-needed)
      (if-let [fuse (first (filter #(= "fuse" (:type %)) items))]
        (str "дойди до клетки (" (:x fuse) "," (:y fuse)
             ") и подними предохранитель командой «подними предохранитель».")
        (if-let [[enemy-id enemy] (first (filter #(= "normal" (:type (val %))) enemies))]
          (str "дойди до района врага " enemy-id " (сейчас он на клетке ("
               (:x enemy) "," (:y enemy) ")), победи его командой «ударь "
               enemy-id "» и подбери выпавший предохранитель.")
          (if-let [[ally-id ally] (first (filter (fn [[other-id other-player]]
                                                  (and (not= other-id player-id)
                                                       (some #{"fuse"} (:inventory other-player))))
                                                (:players @game-state)))]
            (str "попроси игрока " (:name ally) " передать предохранитель командой «передай предохранитель "
                 ally-id "».")
            "проверь карту: предохранитель лежит на клетке (3,10). Второй выпадает из north_guard, который появляется на клетке (5,6); после убийства подбери предохранитель на клетке его гибели.")))

      (not (contains? stations "A"))
      "дойди до подстанции A на клетке (6,17) и установи предохранитель командой «установи предохранитель»."

      (not (contains? stations "B"))
      "дойди до подстанции B на клетке (24,17) и установи предохранитель командой «установи предохранитель»."

      (get enemies "core_guard")
      (let [boss (get enemies "core_guard")]
        (str "пройди через открывшиеся ворота и победи core_guard в районе клетки ("
             (:x boss) "," (:y boss) ") командой «ударь core_guard»."))

      (some #(= "core" (:type %)) items)
      (let [core (first (filter #(= "core" (:type %)) items))]
        (str "дойди до клетки (" (:x core) "," (:y core)
             ") и подними ядро командой «подними ядро»."))

      :else
      "дойди до маяка на клетке (27,27) и активируй его командой «активируй маяк».")))

(def ^:private item-pickup-commands
  {"pistol" "подними пистолет"
   "ammo" "подними патроны"
   "rifle" "подними винтовку"
   "shotgun" "подними дробовик"
   "smg" "подними автомат"
   "fuse" "подними предохранитель"
   "core" "подними ядро"
   "medkit" "подними аптечку"})

(def ^:private item-display-names
  {"pistol" "пистолет"
   "ammo" "патроны"
   "rifle" "винтовка"
   "shotgun" "дробовик"
   "smg" "автомат"
   "fuse" "предохранитель"
   "core" "ядро"
   "medkit" "аптечка"})

(defn- loot-alert-delivery [player-id]
  (let [player (get-in @game-state [:players player-id])
        x (:x player)
        y (:y player)
        loot (filter #(and (= x (:x %)) (= y (:y %))) (:items @game-state))]
    (when (seq loot)
      (let [descriptions (map (fn [{:keys [type count]}]
                                (str (get item-display-names type type)
                                     (when (and (= type "ammo") count)
                                       (str " (" count " шт.)"))))
                              loot)
            commands (distinct (keep #(get item-pickup-commands (:type %)) loot))]
        {:recipients [player-id]
         :line (str "ответ|ок|На этой клетке есть лут: "
                    (clojure.string/join ", " descriptions)
                    ". Для подбора введи: "
                    (clojure.string/join ", " (map #(str "«" % "»") commands)))}))))

(defn- vision-delivery? [line]
  (or (= line "обзор|начало")
      (= line "обзор|конец")
      (str/starts-with? line "видимая_клетка|")
      (str/starts-with? line "видимый_враг|")
      (str/starts-with? line "видимый_предмет|")
      (str/starts-with? line "видимый_игрок|")))

;; ==========================================
;; 5. ДВИЖЕНИЕ И ВЗАИМОДЕЙСТВИЕ
;; ==========================================
(defn move-player [player-id direction]
  (dosync
   (let [current-pos (get-player-pos player-id) x (:x current-pos) y (:y current-pos)
         new-pos (case direction
                   "north" {:x x :y (dec y)} "south" {:x x :y (inc y)}
                   "west"  {:x (dec x) :y y} "east"  {:x (inc x) :y y}
                   current-pos)]
     (if (is-blocked? (:x new-pos) (:y new-pos))
       {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Там стена, нельзя пройти!"}]}
       (do
         (alter game-state update-in [:players player-id] merge new-pos)
         (let [v-lines (clojure.string/split-lines (format-vision player-id))
               v-dels (map (fn [line] {:recipients [player-id] :line line}) v-lines)]
           {:deliveries (vec (concat
                              [{:recipients [player-id] :line (str "ответ|ок|Вы переместились на " (:x new-pos) "," (:y new-pos))}]
                              v-dels
                              [{:recipients (get-all-players)
                                :line (str "событие|движение|" player-id "|" (:x new-pos) "|" (:y new-pos))}]))})))))
)

(defn pickup-item [player-id item-type]
  (let [p-pos (get-player-pos player-id) x (:x p-pos) y (:y p-pos)
        items (:items @game-state)
        item (first (filter #(and (= (:type %) item-type) (= (:x %) x) (= (:y %) y)) items))
        quantity (if (= item-type "ammo") (or (:count item) 1) 1)]
    (if item
      (do
        (dosync (alter game-state update :items (fn [lst] (remove #(= % item) lst)))
                (alter game-state update-in [:players player-id :inventory] (fnil into []) (repeat quantity item-type)))
        {:deliveries [{:recipients [player-id] :line (str "ответ|ок|Вы подобрали " item-type)}
                      {:recipients (get-all-players)
                       :line (str "событие|предмет_поднят|" player-id "|" item-type "|" x "|" y)}]})
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Здесь нет такого предмета"}]})))

(defn transfer-item
  ([player-id item target-id]
   (transfer-item player-id item target-id 1))
  ([player-id item target-id quantity]
   (let [item-eng (case item
                    "пистолет" "pistol"
                    "винтовка" "rifle"
                    "дробовик" "shotgun"
                    "автомат" "smg"
                    "патроны" "ammo"
                    "аптечка" "medkit"
                    "предохранитель" "fuse"
                    "ядро" "core"
                    item)
         outcome
         (dosync
          (let [p-pos (get-in @game-state [:players player-id])
                t-pos (get-in @game-state [:players target-id])
                inventory (:inventory p-pos)
                item-count (count (filter #{item-eng} inventory))]
            (cond
              (nil? p-pos) :player-not-found
              (nil? t-pos) :target-not-found
              (not (and (integer? quantity) (pos? quantity))) :invalid-quantity
              (and (not= item-eng "ammo") (> quantity 1)) :multiple-non-ammo-items
              (> (get-distance (:x p-pos) (:y p-pos) (:x t-pos) (:y t-pos)) 1) :too-far
              (> quantity item-count) (if (zero? item-count) :item-not-found :insufficient-items)
              :else
              (do
                (alter game-state update-in [:players player-id :inventory]
                       (fn [items]
                         (loop [items items, to-remove quantity, kept []]
                           (if (empty? items)
                             kept
                             (if (and (pos? to-remove) (= item-eng (first items)))
                               (recur (rest items) (dec to-remove) kept)
                               (recur (rest items) to-remove (conj kept (first items))))))))
                (alter game-state update-in [:players target-id :inventory]
                       (fnil into []) (repeat quantity item-eng))
                :ok))))]
     (if (= :ok outcome)
       {:deliveries [{:recipients [player-id] :line (str "ответ|ок|Вы передали " quantity " " item)}
                     {:recipients [target-id] :line (str "ответ|ок|Вы получили " quantity " " item)}]}
       {:deliveries
        [{:recipients [player-id]
          :line (case outcome
                  :player-not-found "ответ|ошибка|Игрок не найден"
                  :target-not-found "ответ|ошибка|Игрок не найден"
                  :invalid-quantity "ответ|ошибка|Количество должно быть положительным числом"
                  :multiple-non-ammo-items "ответ|ошибка|Можно передать только один предмет"
                  :too-far "ответ|ошибка|Игрок слишком далеко"
                  :insufficient-items "ответ|ошибка|У вас недостаточно предметов"
                  "ответ|ошибка|У вас нет этого предмета")}]}))))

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
                    (alter game-state update-in [:players player-id :inventory]
                           (fn [inventory]
                             (let [index (.indexOf inventory "fuse")]
                               (vec (concat (subvec inventory 0 index)
                                            (subvec inventory (inc index))))))))
            {:deliveries [{:recipients [player-id] :line "ответ|ок|Подстанция включена!"}
                          {:recipients (get-all-players) :line (str "событие|подстанция_включена|" station-id)}]})
        {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Нет предохранителя"}]})
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Вы не на подстанции"}]})))

(defn activate-beacon [player-id]
  (let [player-pos (get-player-pos player-id)
        has-core? (some #{"core"} (get-in @game-state [:players player-id :inventory]))]
    (if (and (= [(:x player-pos) (:y player-pos)] [27 27]) has-core?)
      (do
        (dosync
         (alter game-state update-in [:players player-id :inventory]
                (fn [inventory] (vec (remove #{"core"} inventory))))
         (alter game-state assoc :game-over true :mission-status :completed))
        {:deliveries [{:recipients (get-all-players) :line "событие|миссия_завершена"}]})
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Вы не у маяка или у вас нет ядра"}]})))

;; ==========================================
;; 6. ОБРАБОТКА КОМАНД (API)
;; ==========================================
(defn parse-command [raw-line] (str/trim raw-line))

(defn handle-command [player-id raw-line]
  ;; Действие и AI-шаг транзакционно раздельны; AI вызывается после любого
  ;; обычного ввода, даже если его результат — отказ (чат обрабатывается выше).
  (let [cmd (parse-command raw-line)
        is-chatting? (get-in @game-state [:players player-id :is-chatting])
        is-game-over? (or (:game-over @game-state) (= (:mission-status @game-state) :completed))]
    
    ;; Если игра окончена, разрешаем только чат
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

                       (str/starts-with? cmd "ударь ")
                       (let [target-id (str/trim (subs cmd 6))]
                         (if (contains? (:players @game-state) target-id)
                           (attack-player player-id target-id)
                           (attack-enemy player-id target-id)))
                       (str/starts-with? cmd "атакуй ") (attack-direction player-id (str/trim (subs cmd 7)))

                       (= cmd "w") (move-player player-id "north") 
                       (= cmd "s") (move-player player-id "south")
                       (= cmd "a") (move-player player-id "west")  
                       (= cmd "d") (move-player player-id "east")
                       
                       ;; ПЕРЕДАЧА И ПРИВЕТСТВИЕ
                       (str/starts-with? cmd "передай патроны ")
                       (let [[_ _ quantity target-id & extra] (str/split cmd #"\s+")
                             amount (when (and target-id (empty? extra)) (parse-long quantity))]
                         (if (and amount (pos? amount))
                           (transfer-item player-id "ammo" target-id amount)
                           {:deliveries [{:recipients [player-id]
                                          :line "ответ|ошибка|Формат: передай патроны <количество> <player-id>"}]}))
                       
                       (str/starts-with? cmd "передай ")
                       (let [parts (str/split cmd #"\s+")]
                         (if (= 3 (count parts))
                           (transfer-item player-id (nth parts 1) (nth parts 2))
                           {:deliveries [{:recipients [player-id]
                                          :line "ответ|ошибка|Формат: передай <предмет> <player-id>"}]}))
                       
                       (str/starts-with? cmd "привет ") 
                       (greet-player player-id (str/trim (subs cmd 7)))

                       (= cmd "установи предохранитель") 
                       (let [x (:x (get-player-pos player-id))] (if (= x 6) (activate-station player-id "A") (activate-station player-id "B")))
                       
                       (= cmd "подними патроны") (pickup-item player-id "ammo")
                       (= cmd "подними пистолет") (pickup-item player-id "pistol")
                       (= cmd "подними винтовку") (pickup-item player-id "rifle")
                       (= cmd "подними дробовик") (pickup-item player-id "shotgun")
                       (= cmd "подними автомат") (pickup-item player-id "smg")
                       (= cmd "подними предохранитель") (pickup-item player-id "fuse")
                       (= cmd "подними ядро") (pickup-item player-id "core")
                       (= cmd "подними аптечку") (pickup-item player-id "medkit")
                       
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
          
          (let [enemy-deliveries (move-enemies player-id)
                proximity-alerts (into (enemy-proximity-deliveries)
                                       (wall-proximity-deliveries))
                player-dead? (<= (get-in @game-state [:players player-id :hp]) 0)
                progression-made? (some (fn [{:keys [line]}]
                                          (or (str/starts-with? line "ответ|ок|Вы подобрали ")
                                              (str/starts-with? line "ответ|ок|Подстанция включена!")
                                              (str/includes? line " убит с помощью ")))
                                        (:deliveries result))
                moved-successfully? (some #(str/starts-with? (:line %) "ответ|ок|Вы переместились на ")
                                          (:deliveries result))
                loot-alerts (when (and moved-successfully? (not player-dead?))
                              (if-let [alert (loot-alert-delivery player-id)] [alert]))
                hint-deliveries (when (and progression-made? (not player-dead?))
                                  [{:recipients (get-all-players)
                                    :line (str "чат|system|Система|Следующий шаг: "
                                               (next-step-hint player-id))}])
                result (if player-dead?
                         (update (handle-player-death player-id) :deliveries
                                 #(vec (concat enemy-deliveries proximity-alerts %)))
                         (update result :deliveries into
                                 (concat enemy-deliveries proximity-alerts
                                         loot-alerts hint-deliveries)))
                vision-lines (clojure.string/split-lines (format-vision player-id))
                vision-deliveries (map (fn [line]
                                         {:recipients [player-id] :line line})
                                       vision-lines)
                deliveries (remove #(vision-delivery? (:line %))
                                   (:deliveries result))]
            (assoc result :deliveries
                   (vec (concat deliveries vision-deliveries)))))))))

;; ==========================================
;; 7. ЖИЗНЕННЫЙ ЦИКЛ ИГРОКА
;; ==========================================
(defn join-player [name]
  (let [current-players (:players @game-state)
        player-id (str "player-" (rand-int 1000))
        is-game-over? (or (:game-over @game-state)
                          (= (:mission-status @game-state) :completed))]
    (cond
      is-game-over?
      {:error-line "ошибка|Миссия завершена"}

      (some #(= (:name (val %)) name) current-players)
      {:error-line "ошибка|Имя уже занято"}

      (>= (count current-players) 4)
      {:error-line "ошибка|Лимит игроков достигнут"}

      :else
      (do
        (dosync (alter game-state assoc-in [:players player-id]
                       {:x 1 :y 1 :hp 10 :inventory [] :name name :is-chatting false
                        :visible-enemies #{} :visible-walls (adjacent-wall-cells 1 1)}))
        (let [v-lines (clojure.string/split-lines (format-vision player-id))
              v-dels (map (fn [line] {:recipients [player-id] :line line}) v-lines)
              deliveries (concat
                          [{:recipients [player-id] :line (str "привет|" player-id "|" name)}]
                          [{:recipients [player-id]
                            :line (str "ответ|ок|Следующий шаг: " (next-step-hint player-id))}]
                          v-dels
                          [{:recipients (get-all-players)
                            :line (str "событие|игрок_подключился|" player-id "|" name "|1|1")}]
                          (enemy-proximity-deliveries))]
          {:player-id player-id :deliveries (vec deliveries)})))))

(defn leave-player [player-id]
  (dosync (alter game-state update :players dissoc player-id))
  {:deliveries [{:recipients (get-all-players) :line (str "событие|игрок_отключился|" player-id)}]})
