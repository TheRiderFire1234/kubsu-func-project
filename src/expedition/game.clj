(ns expedition.game
  (:require [clojure.string :as str]))

;; 1. Глобальное состояние (STM)
(def game-state
  (ref {:map {}
        :players {"player1" {:x 1 :y 1 :hp 10}} 
        ;; Добавили врага (охранника)
        :enemies {"north_guard" {:x 5 :y 6 :hp 6}}
        ;; Добавили предметы (пистолет и патроны)
        :items [{:type "pistol" :x 3 :y 3}
                {:type "ammo" :x 3 :y 3 :count 6}]}))

;; 2. Проверка на границы
(defn is-wall? [x y]
  (or (<= x 0) (>= x 29) (<= y 0) (>= y 29)))

;; 3. Внутренние стены
(defn is-internal-wall? [x y]
  (cond
    (= x 9) (and (>= y 2) (<= y 12) (not (= y 5)))
    (= x 20) (and (>= y 2) (<= y 12) (not (= y 8)))
    (= y 13) (and (>= x 1) (<= x 28) (not (or (= x 4) (= x 14) (= x 25))))
    (= y 22) (and (>= x 1) (<= x 28) (not (or (= x 7) (= x 15) (= x 27))))
    :else false))

;; 4. Главная проверка на проходимость
(defn is-blocked? [x y]
  (or (is-wall? x y) 
      (is-internal-wall? x y)
      (= [x y] [15 17])))

;; 5. Проверка видимости (Туман войны)
(defn in-vision? [x1 y1 x2 y2]
  (<= (+ (Math/abs (- x1 x2)) 
         (Math/abs (- y1 y2))) 
      4))

;; 6. Форматирование одной клетки (ВОТ ОНА!)
(defn format-vision-cell [x y]
  (if (is-blocked? x y)
    (str "видимая_клетка|" x "|" y "|стена|стена")
    (str "видимая_клетка|" x "|" y "|проходима|луг")))

;; 7. Функция движения
(defn move-player [player-id direction]
  (dosync
   (let [current-pos (get-in @game-state [:players player-id])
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

;; 8. Парсинг команд
(defn parse-command [raw-line]
  (str/trim raw-line))

;; 9. Получение координат
(defn get-player-pos [player-id]
  (get-in @game-state [:players player-id]))

;; 10. Сборка обзора
(defn format-vision [player-id]
  (let [player-pos (get-player-pos player-id)
        x (:x player-pos)
        y (:y player-pos)
        cells (for [dx (range -4 5)
                    dy (range -4 5)
                    ;; Добавили проверку, что клетка не выходит за края карты!
                    :when (and (<= 0 (+ x dx) 29) 
                               (<= 0 (+ y dy) 29)
                               (in-vision? x y (+ x dx) (+ y dy)))]
                (format-vision-cell (+ x dx) (+ y dy)))]
    (str "обзор|начало\n"
         (clojure.string/join "\n" cells)
         "\nобзор|конец")))

;; 11. Обработка команд
(defn handle-command [player-id raw-line]
  (let [cmd (parse-command raw-line)]
    (case cmd
      "w" (move-player player-id "north")
      "s" (move-player player-id "south")
      "a" (move-player player-id "west")
      "d" (move-player player-id "east")
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Неизвестная команда"}]})))

;; 12. Подключение игрока
(defn join-player [name]
  (let [player-id (str "player-" (rand-int 1000))]
    (dosync
     (alter game-state assoc-in [:players player-id] {:x 1 :y 1 :hp 10}))
    {:deliveries [{:recipients [player-id] :line (str "привет|" player-id "|" name)}]}))

;; 13. Отключение
(defn leave-player [player-id]
  {:deliveries []})