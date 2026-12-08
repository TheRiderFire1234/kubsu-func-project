(ns expedition.game)

;; 1. Глобальное состояние (STM)
(def game-state
  (ref {:map {}
        :players {"player1" {:x 1 :y 1 :hp 10}} ;; Добавили тестового игрока
        :enemies {}
        :items {}}))

;; 2. Заглушки API
(defn join-player [name]
  {:deliveries []})

(defn handle-command [player-id raw-line]
  {:deliveries []})

(defn leave-player [player-id]
  {:deliveries []})

;; 3. Функция движения (Коммит 2)
(defn move-player [player-id direction]
  (dosync
   (let [current-pos (get-in @game-state [:players player-id])
         x (:x current-pos)
         y (:y current-pos)
         ;; Вычисляем новые координаты в зависимости от направления
         new-pos (case direction
                   "north" {:x x :y (dec y)}
                   "south" {:x x :y (inc y)}
                   "west"  {:x (dec x) :y y}
                   "east"  {:x (inc x) :y y}
                   current-pos)] ;; Если направление неизвестно, оставляем как было
     
     ;; Обновляем состояние внутри ref
     (alter game-state update-in [:players player-id] merge new-pos)
     
     ;; Возвращаем результат для сервера
     {:deliveries [{:recipients [player-id] 
                    :line (str "ответ|ок|Вы переместились на " (:x new-pos) "," (:y new-pos))}]})))