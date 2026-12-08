(ns expedition.game)

;; 1. Глобальное состояние (STM)
(def game-state
  (ref {:map {}
        :players {"player1" {:x 1 :y 1 :hp 10}} ;; Тестовый игрок
        :enemies {}
        :items {}}))

;; 2. Функция движения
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
     
     (alter game-state update-in [:players player-id] merge new-pos)
     
     {:deliveries [{:recipients [player-id] 
                    :line (str "ответ|ок|Вы переместились на " (:x new-pos) "," (:y new-pos))}]})))

;; 3. Обработка команд (Код от нейросети)
(defn handle-command [player-id raw-line]
  (case raw-line
    "w" (move-player player-id "north")
    "s" (move-player player-id "south")
    "a" (move-player player-id "west")
    "d" (move-player player-id "east")
    {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Неизвестная команда"}]}))

;; 4. Заглушки API (join-player и leave-player)
(defn join-player [name]
  {:deliveries []})

(defn leave-player [player-id]
  {:deliveries []})