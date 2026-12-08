(ns expedition.game)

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
     
     ;; Проверяем, не стена ли там
     (if (is-wall? (:x new-pos) (:y new-pos))
       ;; Если стена - возвращаем ошибку
       {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Там стена, нельзя пройти!"}]}
       
       ;; Если проходимо - двигаем и возвращаем успех
       (do
         (alter game-state update-in [:players player-id] merge new-pos)
         {:deliveries [{:recipients [player-id] 
                        :line (str "ответ|ок|Вы переместились на " (:x new-pos) "," (:y new-pos))}]})))))

;; 4. Обработка команд
(defn handle-command [player-id raw-line]
  (case raw-line
    "w" (move-player player-id "north")
    "s" (move-player player-id "south")
    "a" (move-player player-id "west")
    "d" (move-player player-id "east")
    {:deliveries [{:recipients [player-id] :line "ответ|ошибка|Неизвестная команда"}]}))

;; 5. Подключение игрока
(defn join-player [name]
  (let [player-id (str "player-" (rand-int 1000))]
    (dosync
     (alter game-state assoc-in [:players player-id] {:x 1 :y 1 :hp 10}))
    {:deliveries [{:recipients [player-id] :line (str "привет|" player-id "|" name)}]}))

;; 6. Отключение игрока (Заглушка)
(defn leave-player [player-id]
  {:deliveries []})