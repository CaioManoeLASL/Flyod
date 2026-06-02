(ns floyd-warshall.core-test
  (:require [clojure.test :refer :all]
            [floyd-warshall.core :refer :all]))

(def INF Double/POSITIVE_INFINITY)

(deftest d0-igual-a-W
  (testing "d0 deve ser igual à matriz W original"
    (is (= W (inicializa-d W)))))

(deftest p0-diagonal-nil
  (testing "diagonal de P0 deve ser nil"
    (let [p0 (inicializa-p W)]
      (doseq [i (range (count W))]
        (is (nil? (get-in p0 [i i])))))))

(deftest p0-sem-aresta-nil
  (testing "P0(i,j) = nil quando não há aresta direta"
    (let [p0 (inicializa-p W)]
      (is (nil? (get-in p0 [0 2])))

      (is (nil? (get-in p0 [0 4]))))))

(deftest p0-com-aresta-retorna-origem
  (testing "P0(i,j) = i quando há aresta direta (i,j)"
    (let [p0 (inicializa-p W)]

      (is (= 0 (get-in p0 [0 1])))

      (is (= 1 (get-in p0 [1 2])))

      (is (= 2 (get-in p0 [2 4]))))))

(deftest distancia-minima-C1-C3
  (testing "Menor caminho C1→C3 deve ser 5 (C1→C2→C3)"
    (let [passos  (floyd-warshall W)
          d-final (first (last passos))]
      (is (= 5.0 (get-in d-final [0 2]))))))

(deftest distancia-minima-C1-C5
  (testing "Menor caminho C1→C5 deve ser 6 (C1→C2→C3→C5)"
    (let [passos  (floyd-warshall W)
          d-final (first (last passos))]
      (is (= 6.0 (get-in d-final [0 4]))))))

(deftest distancia-minima-C1-C4
  (testing "Menor caminho C1→C4 deve ser 8 (direto ou via C2→C3→C5→C4)"
    (let [passos  (floyd-warshall W)
          d-final (first (last passos))]
      (is (= 8.0 (get-in d-final [0 3]))))))

(deftest diagonal-zero
  (testing "Distância de qualquer centro para si mesmo deve ser 0"
    (let [passos  (floyd-warshall W)
          d-final (first (last passos))]
      (doseq [i (range (count W))]
        (is (= 0.0 (get-in d-final [i i])))))))

(deftest reconstrucao-caminho-C1-C5
  (testing "Caminho reconstruído C1→C5 deve ser [1 2 3 5]"
    (let [passos  (floyd-warshall W)
          [d-final p-final] (last passos)]
      (is (= [1 2 3 5] (reconstroi-caminho p-final 0 4))))))
