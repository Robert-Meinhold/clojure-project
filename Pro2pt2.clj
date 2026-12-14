;Do not copy

(ns Pro2pt2
  (:gen-class))

;[x'] = [a b][x] = [ax + by]      meaning [a*x]+[b*y]
;[y'] = [c d][y] = [cx + dy] also meaning [c*x]+[d*y]

;simplification list
;(+ x 0) = x /
;(+ 0 x) = x /
;(* 0 x) = 0 /
;(* x 0) = 0 /
;(* 1 x) = x /
;(* x 1) = x /


(defn recSim [one]
  (if (not (list? one))
    one
    (let [temp5 (first one)
          x (recSim (second one))
          y (recSim (last one))]
      (cond
        (and (= temp5 '+) (= x 0)) y
        (and (= temp5 '+) (= y 0)) x
        (and (= temp5 '*) (= x 0)) 0
        (and (= temp5 '*) (= y 0)) 0
        (and (= temp5 '*) (= x 1)) y
        (and (= temp5 '*) (= y 1)) x
        (and (= temp5 '+) (number? x) (number? y)) (+ x y)
        (and (= temp5 '*) (number? x) (number? y)) (* x y)
        (and (= temp5 '*) (= x -1)) (list '- y)
        :else (list temp5 x y))))
)
(defn transform [a b c d xy]
  (let[
       a (recSim a)
       b (recSim b)
       c (recSim c)
       d (recSim d)
       ]
  (def x (first xy))
  (def y (second xy))
  (def ax
    (cond
      (or (= x 0) (= a 0)) 0
      (= a 1) x
      (= x 1) a
      (and (number? x) (number? a)) (* a x)
      :else (list '* a x)))
  (def by
    (cond
      (or (= y 0) (= b 0)) 0
      (= b 1) y
      (= y 1) b
      (and (number? b) (number? y)) (* b y)
      :else (list '* b y)))
  (def cx
    (cond
      (or (= x 0) (= c 0)) 0
      (= c 1) x
      (= x 1) c
      (and (number? x) (number? c)) (* c x)
      :else (list '* c x)))
  (def dy
    (cond
      (or (= y 0) (= d 0)) 0
      (= d 1) y
      (= y 1) d
      (and (number? d) (number? y)) (* d y)
      :else (list '* d y)))

  (def finX
    (cond
      (= ax 0) by
      (= by 0) ax
      (and (number? ax) (number? by)) (+ ax by)
      :else (list '+ ax by)))

  (def finY
    (cond
      (= cx 0) dy
      (= dy 0) cx
      (and (number? cx) (number? dy)) (+ cx dy)
      :else (list '+ cx dy)))
  ;(def finX (recSim finX))
  ;(def finY (recSim finY))
  [finX finY]
  ))


(defn evalexp [exp bindings]

  (let [
        temp (rest exp)
        abcd (first temp)
        ab (first abcd)
        a (first ab)
        b (second ab)
        cd (second abcd)
        c (first cd)
        d (second cd)]

  (doseq [temp2 (keys bindings)]
    (when(= temp2 'a) (def a (get bindings 'a)))
    (when(= temp2 'b) (def b (get bindings 'b)))
    (when(= temp2 'c) (def c (get bindings 'c)))
    (when(= temp2 'd) (def d (get bindings 'd))))



  (def xy (nth exp 2))
  (if (= 'transform (first xy))
    (def xy (evalexp xy bindings)))

  ;(println xy)

  (doseq [temp2 (keys bindings)]
    (def x (first xy))
    (def y (second xy))
    (when(= temp2 'x) (def x (get bindings 'x)))
    (when(= temp2 'y) (def y (get bindings 'y)))
    (def xy [x y]))
  ;(println xy)
  (transform a b c d xy)
  ))

(defn -main [& args]
  (def p1 '(transform [[a 3] [0 0]] [x y]))
  (def p2 '(transform [[1 0] [0 (+ x 3)]] [(* x 2) y]))
  (def p3 '(transform [[0 0] [1 (+ 0 (+ 0 a))]] (transform [[2 0] [0 2]] (transform [[-1 0] [0 -1]] [x 2]))))

  (println (evalexp p2 '{}))

  )

;test binding: a 2, b 0, c 0, d 1, x (+ x 5), y y

;[x'] = [a b][x] = [ax + by]      meaning [a*x]+[b*y]
;[y'] = [c d][y] = [cx + dy] also meaning [c*x]+[d*y]

;(def a (get bindings 'a 'a))
;(def b (get bindings 'b 'b))
;(def c (get bindings 'c 'c))
;(def d (get bindings 'd 'd))

;(def b (cond
;         (= temp2 'b) (get bindings 'b)))
;(def c (cond
;         (= temp2 'c) (get bindings 'c)))
;(def d (cond
;         (= temp2 'd) (get bindings 'd)))

;  (def by (if (or (= y 0) (= b 0))
;            0
;            (list * b y)))
;  (def cx (if (or (= x 0) (= c 0))
;            0
;            (list * c x)))
;  (def dy (if (or (= y 0) (= d 0))
;            0
;            (list * d y)))

;(doseq [temp2 (keys bindings)]
;  (when(= temp2 'a) (def a (get bindings 'a)))
;  (when(= temp2 'b) (def b (get bindings 'b)))
;  (when(= temp2 'c) (def c (get bindings 'c)))
;  (when(= temp2 'd) (def d (get bindings 'd))))

;
;(def a (get bindings a a))
;(def b (get bindings b b))
;(def c (get bindings c c))
;(def d (get bindings d d))
;
;  (let [
;        z (last one)]
;
;    (if (= (first one) (last one))
;      (def out one)
;      (def out
;        (cond
;          (and ((first one) '*)((second one) '0)) 0
;          (and ((first one) '+)(second one 0)) (last one)
;          )
;        (println out))
;      )
;    out


;duck explain recSim
;list check -returns number (simplist form)
;            \-- if not, split into left and right side (x and y), attempt all simplifcation on both sides. -- no list - simplified
;                                                                                                   \-- if cant simplify anymore rebuilds list and returns

;just want to say, it took me 1.5 hours to realize that the following variables being global was the issue