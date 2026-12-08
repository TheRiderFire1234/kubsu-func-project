(ns expedition.game
  (:require [clojure.string :as str]))

;; 1. Глобальное состояние (STM)
(def game-state
  (ref {:map {}
        :players {"player1" {:x 1 :y 1 :hp 10}} 
        :enemies {}
        :items {}}))

;; 2. Проверка на границы (30x30)
(defn is-wall? [x y]
  (or (= x 0) (= x 29) (= y 0) (= y 29)))

;; 3. Внутренние стены (Код от нейросети + мои правки)
(defn is-internal-wall? [x y]
  (cond
    (= x 9) (and (>= y 2) (<= y 12) (not (= y 5)))
    (= x 20) (and (>= y 2) (<= y 12) (not (= y 8)))
    (= y 13) (and (>= x 1) (<= x 28) (not (or (= x 4) (= x 14) (= x 25))))
    (= y 22) (and (>= x 1) (<= x 28) (not (or (= x 7) (= x 15) (= x 27)))) ; <- Добавили
    :else false))

;; 4. Главная проверка: можно ли пройти в клетку?
(defn is-blocked? [x y]
  (or (is-wall? x y) 
      (is-internal-wall? x y)
      (= [x y] [15 17]))) ; Дверь хранилища (пока закрыта)

;; 5. Функция движения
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
     
     ;; Используем нашу новую функцию is-blocked?
     (if (is-blocked? (:x new-pos) (:y new-pos))
       {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Там стена, нельзя пройти!"}]}
       (do
         (alter game-state update-in [:players player-id] merge new-pos)
         {:deliveries [{:recipients [player-id] 
                        :line (str "ответ|ок|Вы переместились на " (:x new-pos) "," (:y new-pos))}]})))))

;; 6. Парсинг команд
(defn parse-command [raw-line]
  (str/trim raw-line))

;; 7. Обработка команд
(defn handle-command [player-id raw-line]
  (let [cmd (parse-command raw-line)]
    (case cmd
      "w" (move-player player-id "north")
      "s" (move-player player-id "south")
      "a" (move-player player-id "west")
      "d" (move-player player-id "east")
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Неизвестная команда"}]})))

;; 8. Подключение игрока
(defn join-player [name]
  (let [player-id (str "player-" (rand-int 1000))]
    (dosync
     (alter game-state assoc-in [:players player-id] {:x 1 :y 1 :hp 10}))
    {:deliveries [{:recipients [player-id] :line (str "привет|" player-id "|" name)}]}))

;; 9. Отключение
(defn leave-player [player-id]
  {:deliveries []})