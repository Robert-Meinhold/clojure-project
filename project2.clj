(ns project2
    (:gen-class))
(def plzWork true)

(defn transform [bigVec pt2]
      (def pt1 (first bigVec))
      (def pt3 (second bigVec))
      (println "test 1"pt1 pt3)

      (if(= (first pt1) 1)
                (def pt1 (vec(second pt1)))
                (if (= (second pt1) 1)
                           (def pt1 (vec(first pt1)))))
      (def list1 (list '* (first pt1) (first pt2)))
      (def list2 (list '* (second pt1) (second pt2)))
      ;(println list1 list2)
      (if(and (number? (second list1))(number? (nth list1 2)))
            (def list1 (eval list1))
            (println list1)
            )
      (if(and (number? (second list2))(number? (nth list2 2)))
            (def list2 (eval list2))
            (println "test 2" list2)
            )
      (def list3 (list '+ list1 list2))
      ;(println list3)
      (if(and (number? (second list3))(number? (nth list3 2)))
            (def list3 [eval list3])
            ;(println list3)
            )
      ;(println list3)
      (if plzWork
            (do
                  ;(println"x' is " list3)
                  (def xAxis list3)
                  (def plzWork false)
                  (transform [pt3 '()] pt2)
                  )
            (do
                  ;(println "y' is " list3)
                  (println [xAxis list3])
                  (def plzWork true)
                  [xAxis list3]
                  )
            )
      )

(defn evalexp [ptL map]
      (println (first ptL))
      (println  (count ptL))
      ;(def temp (nth ptL (- (count ptL) 1)))
      ;(def temp2 (nth temp (- (count temp) 1)))
      ;(println temp)
      ;(println temp2)
      (def temp (second ptL))
      (def point (last ptL))
      (if (= (first point) 'transform)
            (transform temp (evalexp point map))
            (transform temp point))

      ;(transform ab cd xy)
      )

(defn -main [& args]
      ;[x'] = [a b][x] = [ax + by]      meaning [a*x]+[b*y]
      ;[y'] = [c d][y] = [cx + dy] also meaning [c*x]+[d*y]

      (def p1 '(transform [[a 3] [0 0]] [x y]))
      (def p2 '(transform [[1 0] [0 (+ x 3)]] [(* x 2) y]))
      (def p3 '(transform [[0 0] [1 1]]
                          (transform [[2 0] [0 2]]
                                     (transform [[-1 0] [0 -1]] [x 2]))))
      (evalexp p3 {})
      ;(def xy '[x y])
      ;(def ab '[1 0])
      ;(def cd '[0 1])


      )

;simplification list
;(+ x 0) = x
;(+ 0 x) = x
;(* 0 x) = 0
;(* x 0) = 0
;(* 1 x) = x
;(* x 1) = x