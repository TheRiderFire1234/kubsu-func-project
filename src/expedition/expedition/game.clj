(ns expedition.game)

;; 1. Глобальное состояние (STM)
(def game-state
  (ref {:map {}
        :players {}
        :enemies {}
        :items {}}))

;; 2. Заглушки API
(defn join-player [name]
  {:deliveries []})

(defn handle-command [player-id raw-line]
  {:deliveries []})

(defn leave-player [player-id]
  {:deliveries []})