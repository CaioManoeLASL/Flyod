(ns floyd-warshall.core
  (:gen-class))

(def INF Double/POSITIVE_INFINITY)

(def W
  [[0   2   INF 8   INF]
   [INF 0   3   INF INF]
   [INF INF 0   INF 1  ]
   [INF INF 4   0   INF]
   [INF INF INF 5   0  ]])

(defn infinito? [v]
  (= v INF))

(defn formata-valor [v]
  (if (infinito? v)
    "  ∞"
    (format "%3.0f" (double v))))

(defn formata-predecessor [p]
  (if (nil? p)
    " -"
    (str "C" (inc p))))

(defn inicializa-d [W]
  W)

(defn inicializa-p [W]
  (let [n (count W)]
    (mapv (fn [i]
            (mapv (fn [j]
                    (cond
                      (= i j)              nil
                      (infinito? (get-in W [i j])) nil
                      :else                i))
                  (range n)))
          (range n))))

(defn itera-d [d k]
  (let [n (count d)]
    (mapv (fn [i]
            (mapv (fn [j]
                    (let [direto  (get-in d [i j])
                          via-k   (+ (get-in d [i k])
                                     (get-in d [k j]))]
                      (min direto via-k)))
                  (range n)))
          (range n))))

(defn itera-p [d p k]
  (let [n (count d)]
    (mapv (fn [i]
            (mapv (fn [j]
                    (let [direto (get-in d [i j])
                          via-k  (+ (get-in d [i k])
                                    (get-in d [k j]))]
                      (if (< via-k direto)
                        (get-in p [k j])
                        (get-in p [i j]))))
                  (range n)))
          (range n))))

(defn floyd-warshall [W]
  (let [n   (count W)
        d0  (inicializa-d W)
        p0  (inicializa-p W)]
    (reduce
      (fn [passos k]
        (let [[d-prev p-prev] (last passos)
              d-novo (itera-d d-prev k)
              p-novo (itera-p d-prev p-prev k)]
          (conj passos [d-novo p-novo])))
      [[d0 p0]]
      (range n))))

(defn reconstroi-caminho [p origem destino]
  (if (nil? (get-in p [origem destino]))
    nil
    (loop [atual destino
           caminho [destino]]
      (if (= atual origem)
        (mapv inc caminho)
        (let [anterior (get-in p [origem atual])]
          (if (nil? anterior)
            nil
            (recur anterior (cons anterior caminho))))))))

(defn imprime-matriz-d [d k]
  (println (str "\n-- Matriz d" k " (distancias) --"))
  (print "      ")
  (doseq [j (range (count d))]
    (print (format "  C%d" (inc j))))
  (println)
  (doseq [i (range (count d))]
    (print (format "  C%d  " (inc i)))
    (doseq [j (range (count d))]
      (print (formata-valor (get-in d [i j]))))
    (println)))

(defn imprime-matriz-p [p k]
  (println (str "\n-- Matriz P" k " (predecessores) --"))
  (print "      ")
  (doseq [j (range (count p))]
    (print (format "  C%d" (inc j))))
  (println)
  (doseq [i (range (count p))]
    (print (format "  C%d  " (inc i)))
    (doseq [j (range (count p))]
      (print (format "%4s" (formata-predecessor (get-in p [i j])))))
    (println)))

(defn imprime-caminhos [d-final p-final]
  (let [n (count d-final)]
    (println "\n----------------------------------------")
    (println "  ANALISE DE CAMINHOS MAIS CURTOS")
    (println "----------------------------------------")
    (doseq [i (range n)
            j (range n)
            :when (not= i j)]
      (let [dist    (get-in d-final [i j])
            caminho (reconstroi-caminho p-final i j)]
        (if (or (infinito? dist) (nil? caminho))
          (println (format "  C%d => C%d : INALCANCAVEL" (inc i) (inc j)))
          (println (format "  C%d => C%d : %-20s  tempo = %.0fh"
                           (inc i) (inc j)
                           (clojure.string/join " => " (map str caminho))
                           (double dist))))))))

(defn -main [& _args]
  (println "|-----------------------------------------------------|")
  (println "|        FLOYD-WARSHALL - Entrega Rapida               |")
  (println "|------------------------------------------------------|")

  (println "\n Matriz W (entrada):")
  (imprime-matriz-d W 0)

  (let [todos-os-passos (floyd-warshall W)
        n               (count W)]

    ;; Imprime d0/P0
    (let [[d0 p0] (first todos-os-passos)]
      (println "\n------------ INICIALIZACAO ------------")
      (imprime-matriz-d d0 0)
      (imprime-matriz-p p0 0))

    ;; Imprime dk/Pk para k = 1..n
    (doseq [k (range 1 (inc n))]
      (let [[dk pk] (nth todos-os-passos k)]
        (println (str "\n------------ ITERACAO k=" k " (intermediario C" k ") ------------"))
        (imprime-matriz-d dk k)
        (imprime-matriz-p pk k)))

    ;; Resultado final
    (let [[d-final p-final] (last todos-os-passos)]
      (println "\n------------ RESULTADO FINAL (d5 e P5) ------------")
      (println "\nAs matrizes d5 e P5 representam, respectivamente:")
      (println "  O d5(i,j) => tempo MINIMO entre Ci e Cj (considerando todos os intermediarios)")
      (println "  O P5(i,j) => predecessor de Cj no caminho minimo vindo de Ci")
      (imprime-matriz-d d-final 5)
      (imprime-matriz-p p-final 5)
      (imprime-caminhos d-final p-final)))

  (println "\nConcluido."))