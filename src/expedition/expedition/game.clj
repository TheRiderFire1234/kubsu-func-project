(ns expedition.game
  (:require [clojure.string :as str])) ;; <- Добавили :require от нейросети

;; 1. Глобальное состояние (STM)
(def game-state
  (ref {:map {}
        :players {"player1" {:x 1 :y 1 :hp 10}} 
        :enemies {}
        :items {}}))

;; 2. Проверка на стену (границы 30x30)
(defn is-wall? [x y]
  (or (= x 0) (= x 29) (= y 0) (= y 29)))

;; 3. Функция движения (с проверкой стен)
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
     
     (if (is-wall? (:x new-pos) (:y new-pos))
       {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Там стена, нельзя пройти!"}]}
       (do
         (alter game-state update-in [:players player-id] merge new-pos)
         {:deliveries [{:recipients [player-id] 
                        :line (str "ответ|ок|Вы переместились на " (:x new-pos) "," (:y new-pos))}]})))))

;; 4. Функция парсинга команд (Код от нейросети)
(defn parse-command [raw-line]
  (str/trim raw-line))

;; 5. Обработка команд (используем parse-command)
(defn handle-command [player-id raw-line]
  (let [cmd (parse-command raw-line)] ;; Очищаем строку от пробелов
    (case cmd
      "w" (move-player player-id "north")
      "s" (move-player player-id "south")
      "a" (move-player player-id "west")
      "d" (move-player player-id "east")
      {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Неизвестная команда"}]})))

;; 6. Подключение игрока
(defn join-player [name]
  (let [player-id (str "player-" (rand-int 1000))]
    (dosync
     (alter game-state assoc-in [:players player-id] {:x 1 :y 1 :hp 10}))
    {:deliveries [{:recipients [player-id] :line (str "привет|" player-id "|" name)}]}))

;; 7. Отключение игрока
(defn leave-player [player-id]
  {:deliveries []})