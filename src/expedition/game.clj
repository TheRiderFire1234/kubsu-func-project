(ns expedition.game
  (:require [clojure.string :as str]))

;; 1. Глобальное состояние (STM)
(def game-state
  (ref {:map {}
        :players {"player1" {:x 1 :y 1 :hp 10}} 
        :enemies {"north_guard" {:x 5 :y 6 :hp 6}}
        :items [{:type "pistol" :x 3 :y 3}
                {:type "ammo" :x 3 :y 3 :count 6}]}))

;; 2. Базовые функции для работы с игроком
(defn get-player-pos [player-id]
  (get-in @game-state [:players player-id]))

;; 3. Проверка на границы и стены
(defn is-wall? [x y]
  (or (<= x 0) (>= x 29) (<= y 0) (>= y 29)))

(defn is-internal-wall? [x y]
  (cond
    (= x 9) (and (>= y 2) (<= y 12) (not (= y 5)))
    (= x 20) (and (>= y 2) (<= y 12) (not (= y 8)))
    (= y 13) (and (>= x 1) (<= x 28) (not (or (= x 4) (= x 14) (= x 25))))
    (= y 22) (and (>= x 1) (<= x 28) (not (or (= x 7) (= x 15) (= x 27))))
    :else false))

(defn is-blocked? [x y]
  (or (is-wall? x y) 
      (is-internal-wall? x y)
      (= [x y] [15 17])))

;; 4. Математика (Видимость и расстояние)
(defn in-vision? [x1 y1 x2 y2]
  (<= (+ (Math/abs (- x1 x2)) 
         (Math/abs (- y1 y2))) 
      4))

(defn get-distance [x1 y1 x2 y2]
  (+ (Math/abs (- x1 x2)) (Math/abs (- y1 y2))))

;; 5. Форматирование обзора
(defn format-vision-cell [x y]
  (if (is-blocked? x y)
    (str "видимая_клетка|" x "|" y "|стена|стена")
    (str "видимая_клетка|" x "|" y "|проходима|луг")))

;; 6. Боевая система
(defn attack-enemy [player-id enemy-id]
  (let [p-pos (get-player-pos player-id)
        e-pos (get-in @game-state [:enemies enemy-id])
        dist (get-distance (:x p-pos) (:y p-pos) (:x e-pos) (:y e-pos))]
    (if (> dist 1)
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Слишком далеко"}]}
      (dosync
       ;; Сначала просто отнимаем здоровье
       (alter game-state update-in [:enemies enemy-id :hp] dec)
       (let [new-hp (get-in @game-state [:enemies enemy-id :hp])]
         (if (<= new-hp 0)
           ;; Если здоровье упало до 0 или ниже - враг умирает
           (do
             (alter game-state update :enemies dissoc enemy-id)
             (alter game-state update :items conj {:type "ammo" :x (:x e-pos) :y (:y e-pos) :count 4})
             {:deliveries [{:recipients [player-id] :line "ответ|ок|Враг побеждён!"}
                           {:recipients ["all"] :line (str "событие|враг_побеждён|" enemy-id "|" (:x e-pos) "|" (:y e-pos))}]})
           ;; Если враг еще жив
           {:deliveries [{:recipients [player-id] :line "ответ|ок|Вы ударили врага!"}]}))))))

;; 7. Движение
(defn move-player [player-id direction]
  (dosync
   (let [current-pos (get-player-pos player-id)
         x (:x current-pos)
         y (:y current-pos)
         new-pos (case direction
                   "north" {:x x :y (dec y)}
                   "south" {:x x :y (inc y)}
                   "west"  {:x (dec x) :y y}
                   "east"  {:x (inc x) :y y}
                   current-pos)]
     
     (if (is-blocked? (:x new-pos) (:y new-pos))
       {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Там стена, нельзя пройти!"}]}
       (do
         (alter game-state update-in [:players player-id] merge new-pos)
         {:deliveries [{:recipients [player-id] 
                        :line (str "ответ|ок|Вы переместились на " (:x new-pos) "," (:y new-pos))}]})))))

;; 8. Парсинг и обработка команд
(defn parse-command [raw-line]
  (str/trim raw-line))

(defn handle-command [player-id raw-line]
  (let [cmd (parse-command raw-line)]
    (cond
      ;; Если команда начинается с "ударь "
      (str/starts-with? cmd "ударь ")
      (let [enemy-id (str/trim (subs cmd 6))] ;; Отрезаем слово "ударь " (6 символов)
        (attack-enemy player-id enemy-id))

      ;; Движение
      (= cmd "w") (move-player player-id "north")
      (= cmd "s") (move-player player-id "south")
      (= cmd "a") (move-player player-id "west")
      (= cmd "d") (move-player player-id "east")

      ;; Неизвестная команда
      :else {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Неизвестная команда"}]})))

;; 9. Сборка обзора
(defn format-vision [player-id]
  (let [player-pos (get-player-pos player-id)
        x (:x player-pos)
        y (:y player-pos)
        cells (for [dx (range -4 5)
                    dy (range -4 5)
                    :when (and (<= 0 (+ x dx) 29) 
                               (<= 0 (+ y dy) 29)
                               (in-vision? x y (+ x dx) (+ y dy)))]
                (format-vision-cell (+ x dx) (+ y dy)))]
    (str "обзор|начало\n"
         (clojure.string/join "\n" cells)
         "\nобзор|конец")))

;; 10. Подключение и отключение
(defn join-player [name]
  (let [player-id (str "player-" (rand-int 1000))]
    (dosync
     (alter game-state assoc-in [:players player-id] {:x 1 :y 1 :hp 10}))
    {:deliveries [{:recipients [player-id] :line (str "привет|" player-id "|" name)}]}))

(defn leave-player [player-id]
  {:deliveries []})