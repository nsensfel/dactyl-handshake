(ns dactyl-keyboard.dactyl
	(:refer-clojure :exclude [use import])
	(:require
		[clojure.core.matrix :refer [array matrix mmul]]
		[scad-clj.scad :refer :all]
		[scad-clj.model :refer :all]
		[unicode-math.core :refer :all]
	)
)

;; Consider origin (the {0, 0} point) as being on the bottom-left. This is where
;; standard keyboards have their left CTRL key.
;; {column, row} -> column x, row y.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; FORWARD DECLARATIONS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(declare rows-last-index)
(declare columns-last-index)
(declare rows-middle-index)
(declare columns-middle-index)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; PARAMETERS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Height of the square hole in which you put a switch.
(def key-sockets-inner-height 14.15)

;; Width of the square hole in which you put a switch.
(def key-sockets-inner-width 14.15)

; If you use Cherry MX or Gateron switches, this can be turned on.
; If you use other switches such as Kailh, you should set this as false
(def key-sockets-have-side-nubs? true)

;; TODO: what do these actually do?
(def wall-z-offset -8) ; length of the first downward-sloping part of the wall (negative)
(def wall-xy-offset 5) ; offset in the x and/or y direction for the first downward-sloping part of the wall (negative)

;; How thick should the walls be?
;; FIXME: is it really? Difference with shell-thickness need explaining.
(def wall-thickness 2)

;; Total number of rows for the keyboard.
;; Rows are horizontal lines. Higher numbers increase the number of lines.
(defn rows-count [board]
	(case board
		:main 6
		:thumb-cluster 2
		0
	)
)

;; Total number of columns for the keyboard.
;; Columns are vertical lines. Higher numbers increase the length of lines.
(defn columns-count [board]
	(case board
		:main 5
		:thumb-cluster 3
		0
	)
)

;; Index (0 based) of the row to be considered as the middle one.
(defn rows-middle-index [board]
	(case board
		:main (- (rows-count board) 3)
		:thumb-cluster 0
		0
	)
)

;; Index (0 based) of the column to be considered as the middle one.
(defn columns-middle-index [board]
	(case board
		:main 2
		:thumb-cluster 1
		0
	)
)

;; Base curvature of the columns (rads).
(defn columns-base-curvature [board]
	(case board
		:main (/ pi (- 12 6))
		:thumb-cluster -0.1
		0
	)
)

;; Base curvature of the rows (rads).
(defn rows-base-curvature [board]
	(case board
		:main 0
		:thumb-cluster -0.05
		0
	)
)

;; Lets you specify conditions for a key to use the 1-5u format.
;; The default example has none.
(defn key-type [board column _row]
	(case board
		:main
			(cond
				(= column 99) :s1-5u-horizontal
				:else :s1u
			)

		:thumb-cluster :s1u
		:s1u
	)
)

;; Margin between two rows (vertical space between keys).
(defn key-inter-row-margin [board column row]
	(case board
		:main
			(let
				[
					this-rows-middle-index (rows-middle-index board)
					this-rows-last-index (rows-last-index board)
					this-columns-last-index (columns-last-index board)
				]
				(cond
					(and (== row (+ this-rows-middle-index 2)) (== column 0)) 0
					(and (== row (+ this-rows-middle-index 1)) (== column 0)) 12
					;;(and (<= row this-rows-middle-index) (== column 0)) 8
					(== row this-rows-last-index) 7
					(and (> row this-rows-middle-index) (> column 0)) 0
					(< row this-rows-middle-index) 7.5
					(== column this-columns-last-index) 6.5
					:else 4.5
				)
			)

		:thumb-cluster
			(cond
				(and
					(== column (columns-middle-index board))
					(== row (dec (columns-last-index board)))
				)
					6

				:else 2
			)

		0.0
	)
)

;; Margin between two columns (horizontal space between keys).
(defn key-inter-column-margin [board column row]
	(case board
		:main
			(let
				[
					this-rows-middle-index (rows-middle-index board)
					this-columns-last-index (columns-last-index board)
				]
				(cond
					(>= row this-rows-middle-index)
						(*
							(if (== column 0)
								5
								2.5
							)
							(+ 2 (- row this-rows-middle-index))
						)
					(== column this-columns-last-index) 6
					(== column 0) 5
					:else 2.5
				)
			)

		:thumb-cluster 2
		0
	)
)

;; Lets you specify conditions for a key to exist.
;; The default example removes some keys to give room to the thumb cluster.
;; We might want different levels for this:
;; - It's a socket. :socket
;; - It's filled in. :filled
;; - It's void. :void
;; - It's a void but without walls. :void-no-walls
(defn key-status [board column row]
	(case board
		:main
			(let
				[
					this-rows-last-index (rows-last-index board)
					this-columns-last-index (columns-last-index board)
				]
				(cond
					;; Sanity checks:
					(> column this-columns-last-index) :void-no-walls
					(> row this-rows-last-index) :void-no-walls
					(< column 0) :void-no-walls
					(< row 0) :void-no-walls

					;; Last Pinky key
					(and (== column 0) (== row this-rows-last-index)) :filled

					;; Thumb-cluster side
					(== column this-columns-last-index)
						(cond
							;; Too close, the walls would clip into it.
							(or (== row 0) (== row 1)) :void-no-walls

							;; The walls can stay.
							(== row 2) :void

							;; Can't reach this without wrist movement.
							(== row 3) :filled

							:else :socket
						)

					:else :socket
				)
			)

		:thumb-cluster
			(cond
				(> 0 column) :void
				(> 0 row) :void
				(< (columns-last-index board) column) :void
				(< (rows-last-index board) row) :void
				:else :socket
			)

		:void
	)
)

;; Lets you specify specific key offset.
;; The default example has none.
(defn key-offset [board column row]
	(case board
		:main
			(let
				[
					this-rows-middle-index (rows-middle-index board)
					this-rows-last-index (rows-last-index board)
					this-columns-middle-index (columns-middle-index board)
				]
				(cond
					;; impossible cond.
					(and
						(>= row (rows-count board))
						(>= column (columns-count board))
					)
						[0 0 0]

					(== column 0) ;; Pinky. Tough to reach anything.
						(cond
							(== row (+ 2 this-rows-middle-index)) [0 0 20]
							(== row (+ 1 this-rows-middle-index)) [0 0 20]
							(== row this-rows-middle-index) [0 0 10]
							(== row (- this-rows-middle-index 1)) [0 0 5]

							:else [0 0 0]
						)

					(and
						(>= row this-rows-middle-index)
						(== column this-columns-middle-index)
					)
						(if (== row this-rows-last-index)
							[0 0 8]
							[0 0 -3]
						)

					(and (== row this-rows-last-index) (> column 0)) [0 0 10]
					:else [0 0 0]
				)
			)

		:thumb-cluster
			(let
				[
					this-rows-last-index (rows-last-index board)
				]
				(cond
					(and
						(== row this-rows-last-index)
						(or
							(== column 0)
							(== column (columns-last-index board))
						)
					)
						[0 0 10]
					(== row this-rows-last-index) [0 0 8]
					:else [0 0 0]
				)
			)

		[0 0 0]
	)
)

;; Lets you specify specific key rotation (post offset).
;; The default example has none.
(defn key-rotation [board column row]
	(case board
		:main
			(cond
				(== column 0) ;; Pinky.
					(case (- (rows-middle-index board) row)
						-1 [(* 0.03 pi) 0 0]
						[0 0 0]
					)

				(== column (columns-last-index board))
					[0 (* -0.1 pi) 0]

				:else [0 0 0]
			)

		:thumb-cluster [0 0 0]

		[0 0 0]
	)
)

;; Lets you specify specific key column curvature
;; The default example has none.
(defn key-column-curvature [board column row]
	(case board
		:main
			(let
				[
					this-rows-middle-index (rows-middle-index board)
					this-rows-last-index (rows-last-index board)
					this-columns-middle-index (columns-middle-index board)
					this-columns-last-index (columns-last-index board)
				]
				(cond
					(and
						(== row (rows-count board))
						(== column (columns-count board))
					)
						pi ;; impossible cond.

					(== row this-rows-middle-index) ;; center row is not titled.
						0.0

					;;(and (== column 0) (> row rows-middle-index))
						;;(* 1.2 columns-base-curvature) ;; pinky is shorter

					(== row this-rows-last-index)
						(* 0.2 (columns-base-curvature board))

					(and
						(> row this-rows-middle-index)
						(not (== column this-columns-last-index))
					)
						(* 0.5 (columns-base-curvature board))

					(and
						(>= row this-rows-middle-index)
						(== column this-columns-middle-index)
					)
						(* 0.9 (columns-base-curvature board)) ;; middle finger is longer.

					:else (columns-base-curvature board)
				)
			)

		:thumb-cluster (columns-base-curvature board)

		0.0
	)
)

;; Lets you specify specific key row curvature
;; The default example has none.
(defn key-row-curvature [board column row]
	(case board
		:main
			(cond
				(and
					(== row (rows-count board))
					(== column (columns-count board))
				)
					pi ;; impossible cond.

				:else (rows-base-curvature board)
			)

		:thumb-cluster (rows-base-curvature board)

		0.0
	)
)


(def shell-thickness 4.5)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Main Keyboard Settings (excludes the thumb cluster) ;;;;;;;;;;;;;;;;;;;;;;;;;

(def keyboard-center-height 20)

(def keyboard-tenting-angle 0)

;; Padding around the keyboard's outermost switches to avoid any clipping with
;; the walls.
(def bezel-width 4)
(def bezel-depth 1)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; GENERAL UTILITY FUNCTIONS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defn rotate-around-x [angle position]
	(mmul
		[
			[1 0 0]
			[0 (Math/cos angle) (- (Math/sin angle))]
			[0 (Math/sin angle)    (Math/cos angle)]
		]
		position
	)
)

(defn rotate-around-y [angle position]
	(mmul
		[
			[(Math/cos angle)     0 (Math/sin angle)]
			[0                    1 0]
			[(- (Math/sin angle)) 0 (Math/cos angle)]
		]
		position
	)
)

(defn rotate-around-z [angle position]
	(mmul
		[
			[(Math/cos angle) (- (Math/sin angle)) 0]
			[(Math/sin angle) (Math/cos angle)     0]
			[0                0                    1]
		]
		position
	)
)

(defn hull-triangle-mesh [& shapes]
	(apply union
		(map
			(partial apply hull)
			(partition 3 1 shapes)
		)
	)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; COMPUTED PARAMETERS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defn rows-last-index [board] (dec (rows-count board)))
(defn columns-last-index [board] (dec (columns-count board)))

(defn rows-index-list [board] (range 0 (rows-count board)))
(defn columns-index-list [board] (range 0 (columns-count board)))

;;;;;;;;;;;;;;;;;
;; Switch Hole ;;
;;;;;;;;;;;;;;;;;
(def sa-profile-key-height 12.7)

;; Not the same as shell-thickness, perhaps to ensure the socket frames are
;; kept separate from the rest of the shell?
(def key-sockets-thickness 4)
(def key-sockets-side-nub-thickness 4)
(def key-sockets-retention-tab-thickness 1.5)
(def key-sockets-retention-tab-hole-thickness
	(- (+ key-sockets-thickness 0.5) key-sockets-retention-tab-thickness)
)

;; Why different sizes?
(def key-sockets-1u-outer-width 19.05)
(def key-sockets-1u-outer-height key-sockets-1u-outer-width)

(def key-sockets-1-5u-horizontal-outer-width (* 1.5 key-sockets-1u-outer-width))
(def key-sockets-1-5u-horizontal-outer-height key-sockets-1u-outer-height)

(def key-sockets-1-5u-vertical-outer-width key-sockets-1u-outer-width)
(def key-sockets-1-5u-vertical-outer-height
	(* 1.5 key-sockets-1u-outer-height)
)

(def key-socket-1u-filled-shape
	(cube
		key-sockets-1u-outer-width
		key-sockets-1u-outer-height
		(+ key-sockets-thickness 0.5)
	)
)

(defn key-sockets-shape [outer-height outer-width]
	(let
		[
			height-thickness
				(/ (- outer-height key-sockets-inner-height) 2)

			width-thickness
				(/ (- outer-width key-sockets-inner-width) 2)

			top-wall
				(->>
					(cube
						outer-width
						height-thickness
						(+ key-sockets-thickness 0.5)
					)
					(translate
						[
							0
							(+ (/ height-thickness 2) (/ key-sockets-inner-height 2))
							(- (/ key-sockets-thickness 2) 0.25)
						]
					)
				)

			left-wall
				(->>
					(cube
						width-thickness
						outer-height
						(+ key-sockets-thickness 0.5)
					)
					(translate
						[
							(+ (/ width-thickness 2) (/ key-sockets-inner-width 2))
							0
							(- (/ key-sockets-thickness 2) 0.25)
						]
					)
				)

			side-nub
				(->>
					(binding [*fn* 30] (cylinder 1 2.75))
					(rotate (/ π 2) [1 0 0])
					(translate [(+ (/ key-sockets-inner-width 2)) 0 1])
					(hull
						(->>
							(cube 1.5 2.75 key-sockets-side-nub-thickness)
							(translate
								[
									(+ (/ 1.5 2) (/ key-sockets-inner-width 2))
									0
									(/ key-sockets-side-nub-thickness 2)
								]
							)
						)
					)
					(translate
						[
							0
							0
							(- key-sockets-thickness key-sockets-side-nub-thickness)
						]
					)
				)

			plate-half
				(union
					top-wall
					left-wall
					(when key-sockets-have-side-nubs? (with-fn 100 side-nub))
				)

			top-nub
				(->>
					(cube 5 5 key-sockets-retention-tab-hole-thickness)
					(translate
						[
							(+ (/ key-sockets-inner-width 2.5))
							0
							(- (/ key-sockets-retention-tab-hole-thickness 2) 0.5)
						]
					)
				)

			top-nub-pair
				(union
					top-nub
					(->>
						top-nub
						(mirror [1 0 0])
						(mirror [0 1 0])
					)
				)
		]
		(difference
			(union
				plate-half
				(->>
					plate-half
					(mirror [1 0 0])
					(mirror [0 1 0])
				)
			)
			(->>
				top-nub-pair
				(rotate (/ pi 2) [0 0 1])
			)
		)
	)
)

(def key-sockets-1u-shape
	(key-sockets-shape
		key-sockets-1u-outer-height
		key-sockets-1u-outer-width
	)
)

(def key-sockets-1-5u-horizontal-shape
	(key-sockets-shape
		key-sockets-1-5u-horizontal-outer-height
		key-sockets-1-5u-horizontal-outer-width
	)
)

(def key-sockets-1-5u-vertical-shape
	(key-sockets-shape
		key-sockets-1-5u-vertical-outer-height
		key-sockets-1-5u-vertical-outer-width
	)
)

;;;;;;;;;;;;;;;;
;; SA Keycaps ;;
;;;;;;;;;;;;;;;;

(def sa-length 18.25)
(def sa-double-length 37.5)
(def sa-cap {1 (let [bl2 (/ 18.5 2)
                     m (/ 17 2)
                     key-cap (hull (->> (polygon [[bl2 bl2] [bl2 (- bl2)] [(- bl2) (- bl2)] [(- bl2) bl2]])
                                        (extrude-linear {:height 0.1 :twist 0 :convexity 0})
                                        (translate [0 0 0.05]))
                                   (->> (polygon [[m m] [m (- m)] [(- m) (- m)] [(- m) m]])
                                        (extrude-linear {:height 0.1 :twist 0 :convexity 0})
                                        (translate [0 0 6]))
                                   (->> (polygon [[6 6] [6 -6] [-6 -6] [-6 6]])
                                        (extrude-linear {:height 0.1 :twist 0 :convexity 0})
                                        (translate [0 0 12])))]
                 (->> key-cap
                      (translate [0 0 (+ 5 key-sockets-thickness)])
                      (color [220/255 163/255 163/255 1])))
             2 (let [bl2 sa-length
                     bw2 (/ 18.25 2)
                     key-cap (hull (->> (polygon [[bw2 bl2] [bw2 (- bl2)] [(- bw2) (- bl2)] [(- bw2) bl2]])
                                        (extrude-linear {:height 0.1 :twist 0 :convexity 0})
                                        (translate [0 0 0.05]))
                                   (->> (polygon [[6 16] [6 -16] [-6 -16] [-6 16]])
                                        (extrude-linear {:height 0.1 :twist 0 :convexity 0})
                                        (translate [0 0 12])))]
                 (->> key-cap
                      (translate [0 0 (+ 5 key-sockets-thickness)])
                      (color [127/255 159/255 127/255 1])))
             1.5 (let [bl2 (/ 18.25 2)
                       bw2 (/ 27.94 2)
                       key-cap (hull (->> (polygon [[bw2 bl2] [bw2 (- bl2)] [(- bw2) (- bl2)] [(- bw2) bl2]])
                                          (extrude-linear {:height 0.1 :twist 0 :convexity 0})
                                          (translate [0 0 0.05]))
                                     (->> (polygon [[11 6] [-11 6] [-11 -6] [11 -6]])
                                          (extrude-linear {:height 0.1 :twist 0 :convexity 0})
                                          (translate [0 0 12])))]
                   (->> key-cap
                        (translate [0 0 (+ 5 key-sockets-thickness)])
                        (color [240/255 223/255 175/255 1])))})

;; Fill the keyholes instead of placing a a keycap over them
(def keyhole-fill
	(->>
		(cube
			key-sockets-inner-height
			key-sockets-inner-width
			key-sockets-thickness
		)
		(translate [0 0 (/ key-sockets-thickness 2)])
	)
)

;;;;;;;;;;;;;;;;;;;;;;;;;
;; Placement Functions ;;
;;;;;;;;;;;;;;;;;;;;;;;;;
(def cap-top-height (+ key-sockets-thickness sa-profile-key-height))

(defn key-outer-height [board column row]
	(case (key-type board column row)
		:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-height
		:s1-5u-vertical key-sockets-1-5u-vertical-outer-height
		key-sockets-1u-outer-height
	)
)

(defn key-outer-width [board column row]
	(case (key-type board column row)
		:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-width
		:s1-5u-vertical key-sockets-1-5u-vertical-outer-width
		key-sockets-1u-outer-width
	)
)

(declare key-get-position)
(declare key-get-relative-position)

(defn shape-place-at-board-origin
	[
		board
		translate-fn
		rotate-x-fn
		rotate-y-fn
		rotate-z-fn
		shape
	]
	(case board
		:main
			;; Lift to the keyboard's center height.
			(translate-fn
				[0 0 keyboard-center-height]
				;; Apply the keyboard's tenting angle.
				(rotate-y-fn
					keyboard-tenting-angle
					shape
				)
			)

		:thumb-cluster
			(let
				[
					[top-x _top-y _top-z]
						(key-get-relative-position
							board
							(columns-last-index :thumb-cluster)
							0
							[0 0 0]
						)
				]
				(shape-place-at-board-origin
					:main
					translate-fn
					rotate-x-fn
					rotate-y-fn
					rotate-z-fn
					(translate-fn
						(key-get-position :main (columns-last-index :main) 1 [0 0 0])
						(rotate-y-fn
							keyboard-tenting-angle
							(rotate-z-fn
								(* pi -0.18)
								(rotate-y-fn
									(/ pi 2)
									(translate-fn
										;; Trying to set it at the top of the base keyboard key,
										;; but that's not quite right. This may be related to
										;; the computation being centered around a row and column.
										[
											(+
												(/
													(key-outer-height
														:main
														(columns-last-index :main)
														0
													)
													-2
												)
												(/
													(+
														(key-outer-width
															:thumb-cluster
															(columns-last-index :thumb-cluster)
															0
														)
														top-x
													)
													-1.2
												)
											)
											(+
												(/
													(key-outer-width
														:main
														(columns-last-index :main)
														0
													)
													2
												)
												-14
											)
											;; Guessing...
											0;;(+ wall-xy-offset key-sockets-thickness)
										]
										shape
									)
								)
							)
						)
					)
				)
			)

		shape
	)
)

(defn key-apply-geometry
	[
		board
		apply-board-origin
		translate-fn
		rotate-x-fn
		rotate-y-fn
		rotate-z-fn
		column
		row
		shape
	]
	(let
		[
			this-columns-middle-index (columns-middle-index board)
			this-rows-middle-index (rows-middle-index board)

			column-range-sign (if (< this-columns-middle-index column) 1 -1)
			column-parent-relative-indices
				(reverse
					(if (< this-columns-middle-index column)
						(range 0 (- column this-columns-middle-index))
						(range 0 (- this-columns-middle-index column))
					)
				)

			row-range-sign (if (< this-rows-middle-index row) 1 -1)
			row-parent-relative-indices
				(reverse
					(if (< this-rows-middle-index row)
						(range 0 (- row this-rows-middle-index))
						(range 0 (- this-rows-middle-index row))
					)
				)

			rotations (key-rotation board column row)
			rotation-x (nth rotations 0)
			rotation-y (nth rotations 1)
			rotation-z (nth rotations 2)

			adjusted-shape
				(translate-fn
					(key-offset board column row)
					(rotate-x-fn
						rotation-x
						(rotate-y-fn
							rotation-y
							(rotate-z-fn
								rotation-z
								shape
							)
						)
					)
				)

			placed-in-column
				(if (== this-rows-middle-index row)
					adjusted-shape
					(translate-fn
						[
							0
							(/
								(*
									(key-outer-height
										board
										column
										this-rows-middle-index
									)
									(- row-range-sign)
								)
								2
							)
							0
						]
						(reduce
							(fn [child-shape row-parent-relative-index]
								(let
									[
										row-parent-absolute-index
											(+
												this-rows-middle-index
												(* row-range-sign row-parent-relative-index)
											)
									]
									(rotate-x-fn
										(*
											(key-column-curvature
												board
												column
												row-parent-absolute-index
											)
											row-range-sign
										)
										(translate-fn
											[
												0
												(*
													row-range-sign
													(+
														(key-inter-row-margin
															board
															column
															row-parent-absolute-index
														)
														(key-outer-height
															board
															column
															row-parent-absolute-index
														)
													)
												)
												0
											]
											child-shape
										)
									)
								)
							)
							(rotate-x-fn
								(*
									(key-column-curvature board column row)
									row-range-sign
								)
								(translate-fn
									[
										0
										(*
											(/
												(+
													(key-outer-height board column row)
													(key-inter-row-margin board column row)
												)
												2
											)
											row-range-sign
										)
										0
									]
									adjusted-shape
								)
							)
							row-parent-relative-indices
						)
					)
				)

			placed-in-column-and-row
				(if (== this-columns-middle-index column)
					placed-in-column
					(translate-fn
						[
							(/
								(*
									(- column-range-sign)
									(key-outer-width
										board
										columns-middle-index
										row
									)
								)
								2
							)
							0
							0
						]
						(reduce
							(fn [child-step column-parent-relative-index]
								(let
									[
										column-parent-absolute-index
											(+
												this-columns-middle-index
												(*
													column-parent-relative-index
													column-range-sign
												)
											)
									]
									(rotate-y-fn
										(*
											(key-row-curvature
												board
												column-parent-absolute-index
												row
											)
											column-range-sign
										)
										(translate-fn
											[
												(*
													column-range-sign
													(+
														(/
															(key-inter-column-margin
																board
																column-parent-absolute-index
																row
															)
															2
														)
														(key-outer-width
															board
															column-parent-absolute-index
															row
														)
													)
												)
												0
												0
											]
											child-step
										)
									)
								)
							)
							(rotate-y-fn
								(*
									(key-row-curvature board column row)
									column-range-sign
								)
								(translate-fn
									[
										(*
											(/
												(+
													(key-outer-width
														board
														column
														row
													)
													(key-inter-column-margin
														board
														column
														row
													)
												)
												2
											)
											column-range-sign
										)
										0
										0
									]
									placed-in-column
								)
							)
							column-parent-relative-indices
						)
					)
				)
		]
		(if apply-board-origin
			(shape-place-at-board-origin
				board
				translate-fn
				rotate-x-fn
				rotate-y-fn
				rotate-z-fn
				placed-in-column-and-row
			)
			placed-in-column-and-row
		)
	)
)

;; Places a shape at the location of the given key.
(defn shape-place-at-key [board column row shape]
	(key-apply-geometry
		board
		true
		translate
		(fn [angle obj] (rotate angle [1 0 0] obj))
		(fn [angle obj] (rotate angle [0 1 0] obj))
		(fn [angle obj] (rotate angle [0 0 1] obj))
		column
		row
		shape
	)
)

;; Computes the absolute position of a position relative to a key
(defn key-get-position [board column row position]
	(key-apply-geometry
		board
		true
		(partial map +)
		rotate-around-x
		rotate-around-y
		rotate-around-z
		column
		row
		position
	)
)

;; Computes the absolute position of a position relative to a key
(defn key-get-relative-position [board column row position]
	(key-apply-geometry
		board
		false
		(partial map +)
		rotate-around-x
		rotate-around-y
		rotate-around-z
		column
		row
		position
	)
)

(defn key-sockets-all-shapes [board]
	(apply union
		(for
			[
				column (columns-index-list board)
				row (rows-index-list board)
				:when (= (key-status board column row) :socket)
			]
			(->>
				(case (key-type board column row)
					:s1-5u-horizontal key-sockets-1-5u-horizontal-shape
					:s1-5u-vertical key-sockets-1-5u-vertical-shape
					key-sockets-1u-shape
				)

				(shape-place-at-key board column row)
			)
		)
		(for
			[
				column (columns-index-list board)
				row (rows-index-list board)
				:when (= (key-status board column row) :filled)
			]
			(->>
				key-socket-1u-filled-shape
				(shape-place-at-key board column row)
			)
		)
	)
)

(defn key-caps-all-shapes [board]
	(apply union
		(conj
			(for
				[
					column (columns-index-list board)
					row (rows-index-list board)
					:when (= (key-status board column row) :socket)
				]
				(->>
					(sa-cap
						(case (key-type board column row)
							:s1-5u-horizontal 1.5
							:s1-5u-vertical 1.5
							1
						)
					)
					(shape-place-at-key board column row)
				)
			)
		)
	)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; SHELL ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This was called "web" in the previous codebase. I get that it's a web of
;; shapes tying all the keys together, but "web" sounds too close to the Web.
;; It seems like the shell of the keyboard to me.

(def location-dot-size 0.1)
(def location-dot-half-size (/ location-dot-size 2))

(def key-socket-location-dot
	(->>
		(cube location-dot-size location-dot-size shell-thickness)
		(translate [0 0 (+ (/ shell-thickness -2) key-sockets-thickness)])
	)
)

(def key-socket-centered-location-dot
	(translate
		[
			(- location-dot-half-size)
			(- location-dot-half-size)
			0
		]
		(->>
			(cube location-dot-size location-dot-size shell-thickness)
			(translate [0 0 (+ (/ shell-thickness -2) key-sockets-thickness)])
		)
	)
)

;;;; Placement around socket, relative generic functions ;;;;;;;;;;;;;;;;;;;;;;;
(defn shape-place-at-sized-key-sockets-top-middle-relative
	[
		height
		_width
		shape
	]
	(translate
		[
			0
			(/ height 2)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-bottom-middle-relative
	[
		height
		_width
		shape
	]
	(translate
		[
			0
			(/ height -2)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-right-middle-relative
	[
		_height
		width
		shape
	]
	(translate
		[
			(/ width 2)
			0
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-left-middle-relative
	[
		_height
		width
		shape
	]
	(translate
		[
			(/ width 2)
			0
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-top-almost-right-corner-relative
	[
		distance
		height
		width
		shape
	]
	(translate
		[
			(-
				(/ width 2)
				distance
			)
			(/ height 2)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-right-almost-top-corner-relative
	[
		distance
		height
		width
		shape
	]
	(translate
		[
			(/ width 2)
			(- (/ height 2) distance)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-top-almost-left-corner-relative
	[
		distance
		height
		width
		shape
	]
	(translate
		[
			(+
				(/ width -2)
				distance
			)
			(/ height 2)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-left-almost-top-corner-relative
	[
		distance
		height
		width
		shape
	]
	(translate
		[
			(/ width -2)
			(+
				(/ height 2)
				distance
			)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-bottom-almost-left-corner-relative
	[
		distance
		height
		width
		shape
	]
	(translate
		[
			(+ (/ width -2) distance)
			(/ height -2)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-left-almost-bottom-corner-relative
	[
		distance
		height
		width
		shape
	]
	(translate
		[
			(/ width -2)
			(+ (/ height -2) distance)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-bottom-almost-right-corner-relative
	[
		distance
		height
		width
		shape
	]
	(translate
		[
			(- (/ width 2) distance)
			(/ height -2)
			0
		]
		shape
	)
)

(defn shape-place-at-sized-key-sockets-right-almost-bottom-corner-relative
	[
		distance
		height
		width
		shape
	]
	(translate
		[
			(/ width 2)
			(+ (/ height -2) distance)
			0
		]
		shape
	)
)


(defn shape-place-at-sized-key-sockets-top-left-corner-relative
	[
		height
		width
		shape
	]
	(shape-place-at-sized-key-sockets-top-almost-left-corner-relative
		0
		height
		width
		shape
	)
)

(defn shape-place-at-sized-key-sockets-top-right-corner-relative
	[
		height
		width
		shape
	]
	(shape-place-at-sized-key-sockets-top-almost-right-corner-relative
		0
		height
		width
		shape
	)
)

(defn shape-place-at-sized-key-sockets-bottom-left-corner-relative
	[
		height
		width
		shape
	]
	(shape-place-at-sized-key-sockets-bottom-almost-left-corner-relative
		0
		height
		width
		shape
	)
)

(defn shape-place-at-sized-key-sockets-bottom-right-corner-relative
	[
		height
		width
		shape
	]
	(shape-place-at-sized-key-sockets-bottom-almost-right-corner-relative
		0
		height
		width
		shape
	)
)

(defn shape-place-at-sized-key-sockets-relative
	[
		socket-type
		location
		distance
		shape
	]
	(let
		[
			[height width]
				(case socket-type
					:s1-5u-horizontal
						[
							key-sockets-1-5u-horizontal-outer-height
							key-sockets-1-5u-horizontal-outer-width
						]

					:s1-5u-vertical
						[
							key-sockets-1-5u-vertical-outer-height
							key-sockets-1-5u-vertical-outer-width
						]

					[key-sockets-1u-outer-height key-sockets-1u-outer-width]
				)
		]
		(case location
			:top-middle
				(shape-place-at-sized-key-sockets-top-middle-relative
					height
					width
					shape
				)

			:left-middle
				(shape-place-at-sized-key-sockets-left-middle-relative
					height
					width
					shape
				)

			:right-middle
				(shape-place-at-sized-key-sockets-right-middle-relative
					height
					width
					shape
				)

			:bottom-middle
				(shape-place-at-sized-key-sockets-bottom-middle-relative
					height
					width
					shape
				)

			:top-left-corner
				(shape-place-at-sized-key-sockets-top-left-corner-relative
					height
					width
					shape
				)

			:top-right-corner
				(shape-place-at-sized-key-sockets-top-right-corner-relative
					height
					width
					shape
				)

			:bottom-left-corner
				(shape-place-at-sized-key-sockets-bottom-left-corner-relative
					height
					width
					shape
				)

			:bottom-right-corner
				(shape-place-at-sized-key-sockets-bottom-right-corner-relative
					height
					width
					shape
				)

			:top-almost-left-corner
				(shape-place-at-sized-key-sockets-top-almost-left-corner-relative
					distance
					height
					width
					shape
				)

			:top-almost-right-corner
				(shape-place-at-sized-key-sockets-top-almost-right-corner-relative
					distance
					height
					width
					shape
				)

			:left-almost-top-corner
				(shape-place-at-sized-key-sockets-left-almost-top-corner-relative
					distance
					height
					width
					shape
				)

			:left-almost-bottom-corner
				(shape-place-at-sized-key-sockets-left-almost-bottom-corner-relative
					distance
					height
					width
					shape
				)

			:right-almost-top-corner
				(shape-place-at-sized-key-sockets-right-almost-top-corner-relative
					distance
					height
					width
					shape
				)

			:right-almost-bottom-corner
				(shape-place-at-sized-key-sockets-right-almost-bottom-corner-relative
					distance
					height
					width
					shape
				)

			:bottom-almost-left-corner
				(shape-place-at-sized-key-sockets-bottom-almost-left-corner-relative
					distance
					height
					width
					shape
				)

			(shape-place-at-sized-key-sockets-bottom-almost-right-corner-relative
				distance
				height
				width
				shape
			)
		)
	)
)

(defn shape-place-at-key-sockets-relative
	(
		[
			board
			column
			row
			location
			shape
			distance
		]
		(shape-place-at-sized-key-sockets-relative
			(key-type board column row)
			location
			distance
			shape
		)
	)
	(
		[
			board
			column
			row
			location
			shape
		]
		(shape-place-at-sized-key-sockets-relative
			(key-type board column row)
			location
			0
			shape
		)
	)
)

(defn shape-place-at-key-sockets-absolute
	(
		[
			board
			column
			row
			location
			distance
			shape
		]
		(shape-place-at-key
			board
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type board column row)
				location
				distance
				shape
			)
		)
	)
	(
		[
			board
			column
			row
			location
			shape
		]
		(shape-place-at-key
			board
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type board column row)
				location
				0
				shape
			)
		)
	)
)

(defn key-socket-place-absolute-dot
	(
		[
			board
			column
			row
			location
			distance
		]
		(shape-place-at-key
			board
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type board column row)
				location
				distance
				key-socket-centered-location-dot
			)
		)
	)
	(
		[
			board
			column
			row
			location
		]
		(shape-place-at-key
			board
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type board column row)
				location
				0
				key-socket-centered-location-dot
			)
		)
	)
)

(defn key-is-not-void? [board column row]
	(let
		[
			this-key-status (key-status board column row)
		]
		(case this-key-status
			:void false
			:void-no-walls false
			true
		)
	)
)

(defn key-sockets-interconnecting-mesh-shape [board]
	(apply
		union
		(concat
			;; Interconnections within a row.
			(for
				[
					column (columns-index-list board)
					row (rows-index-list board)
					:when (key-is-not-void? board (dec column) row)
				]
				(hull-triangle-mesh
					(key-socket-place-absolute-dot
						board
						(dec column)
						row
						:top-right-corner
					)
					(key-socket-place-absolute-dot
						board
						column
						row
						:top-left-corner
					)
					(key-socket-place-absolute-dot
						board
						(dec column)
						row
						:bottom-right-corner
					)
					(key-socket-place-absolute-dot
						board
						column
						row
						:bottom-left-corner
					)
				)
			)
			;; Interconnections within a column.
			(for
				[
					column (columns-index-list board)
					row (rows-index-list board)
					:when
						(and
							(key-is-not-void? board column (dec row))
							(key-is-not-void? board column row)
						)
				]
				(hull-triangle-mesh
					(key-socket-place-absolute-dot
						board
						column
						(dec row)
						:top-left-corner
					)
					(key-socket-place-absolute-dot
						board
						column
						(dec row)
						:top-right-corner
					)
					(key-socket-place-absolute-dot
						board
						column
						row
						:bottom-left-corner
					)
					(key-socket-place-absolute-dot
						board
						column
						row
						:bottom-right-corner
					)
				)
			)
			;; Diagonal interconnections (little bit not covered by horizontal and
			;; vertical connections).
			(for
				[
					column (columns-index-list board)
					row (rows-index-list board)
					:when
						(and
							(key-is-not-void? board (dec column) (dec row))
							(key-is-not-void? board (dec column) row)
							;;(key-is-not-void? column (dec row))
							;;(key-is-not-void? column row)
						)
				]
				(hull-triangle-mesh
					(key-socket-place-absolute-dot
						board
						(dec column)
						(dec row)
						:top-right-corner
					)
					(key-socket-place-absolute-dot
						board
						column
						(dec row)
						:top-left-corner
					)
					(key-socket-place-absolute-dot
						board
						(dec column)
						row
						:bottom-right-corner
					)
					(key-socket-place-absolute-dot
						board
						column
						row
						:bottom-left-corner
					)
				)
			)
		)
	)
)

(def larger-plate
	(let
		[
			plate-height (/ (- sa-double-length key-sockets-1u-outer-height) 3)
			top-plate
				(->>
					(cube key-sockets-1u-outer-width plate-height shell-thickness)
					(translate
						[
							0
							(/ (+ plate-height key-sockets-1u-outer-height) 2)
							(- key-sockets-thickness (/ shell-thickness 2))
						]
					)
				)
		]
		(union top-plate (mirror [0 1 0] top-plate))
	)
)

(def larger-plate-half
	(let
		[
			plate-height (/ (- sa-double-length key-sockets-1u-outer-height) 3)
			top-plate
				(->>
					(cube key-sockets-1u-outer-width plate-height shell-thickness)
					(translate
						[
							0
							(/ (+ plate-height key-sockets-1u-outer-height) 2)
							(- key-sockets-thickness (/ shell-thickness 2))
						]
					)
				)
		]
		(union top-plate (mirror [0 0 0] top-plate))
	)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; WALL ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defn shape-project-on-ground [height p]
	(->>
		(project p)
		(extrude-linear {:height height :twist 0 :convexity 0})
		(translate [0 0 (- (/ height 2) 10)])
	)
)

(defn hull-to-ground [& p]
	(hull p (shape-project-on-ground 0.001 p))
)

(defn direction-to-vector [direction scale]
	(case direction
		:north [0 scale]
		:south [0 (- scale)]
		:east [scale 0]
		:west [(- scale) 0]
	)
)

;; The wall may have a bezel. This finds a position for that bezel for a given
;; key. I am not seeing that being used much, though. It was previously named
;; left-... so it may not be meant to be used everywhere.
(defn key-get-bezel-position [board column row direction]
	(let
		[
			;; 0.5 because of centering. It reaches edges.
			[key-x-factor key-y-factor] (direction-to-vector direction 0.5)
			[bezel-x-factor bezel-y-factor] (direction-to-vector direction 1)
		]
		(map
			+
			(key-get-position
				board
				column
				row
				[
					(*
						key-x-factor
						(case (key-type board column row)
							:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-width
							:s1-5u-vertical key-sockets-1-5u-vertical-outer-width
							:s1u key-sockets-1u-outer-width
						)
					)
					(*
						key-y-factor
						(case (key-type board column row)
							:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-height
							:s1-5u-vertical key-sockets-1-5u-vertical-outer-height
							:s1u key-sockets-1u-outer-height
						)
					)
					0
				]
			)
			[
				(* bezel-x-factor bezel-width)
				(* bezel-y-factor bezel-width)
				bezel-depth
			]
		)
	)
)

(defn shape-place-at-key-bezel [board column row direction shape]
	(translate (key-get-bezel-position board column row direction) shape)
)

;; This is the little lip all around the case, in three pieces.
(defn case-upper-lip-inner-offset [direction]
	(let
		[
			[x y] (direction-to-vector direction wall-thickness)
		]
		[x y -1]
	)
)

(defn case-upper-lip-outer-offset [xy-offset z-offset direction]
	(let
		[
			[x y] (direction-to-vector direction xy-offset)
		]
		[x y z-offset]
	)
)

(defn case-upper-lip-middle-offset [xy-offset z-offset direction]
	(let
		[
			[x y] (direction-to-vector direction (+ xy-offset wall-thickness))
		]
		[x y z-offset]
	)
)

(defn case-upper-lip-shapes
	(
		[
			xy-offset
			z-offset

			place-function-1
			direction-1
			shape-1

			place-function-2
			direction-2
			shape-2
		]
		(hull-triangle-mesh
			(place-function-1 shape-1)
			(place-function-2 shape-2)
			(place-function-1
				(translate
					(case-upper-lip-inner-offset direction-1)
					shape-1
				)
			)
			(place-function-2
				(translate
					(case-upper-lip-inner-offset direction-2)
					shape-2
				)
			)
			(place-function-1
				(translate
					(case-upper-lip-middle-offset xy-offset z-offset direction-1)
					shape-1
				)
			)
			(place-function-2
				(translate
					(case-upper-lip-middle-offset xy-offset z-offset direction-2)
					shape-2
				)
			)
			(place-function-1
				(translate
					(case-upper-lip-outer-offset xy-offset z-offset direction-1)
					shape-1
				)
			)
			(place-function-2
				(translate
					(case-upper-lip-outer-offset xy-offset z-offset direction-2)
					shape-2
				)
			)
		)
	)
	(
		[
			xy-offset-1
			z-offset-1
			place-function-1
			direction-1
			shape-1

			xy-offset-2
			z-offset-2
			place-function-2
			direction-2
			shape-2
		]
		(hull-triangle-mesh
			(place-function-1 shape-1)
			(place-function-2 shape-2)
			(place-function-1
				(translate
					(case-upper-lip-inner-offset direction-1)
					shape-1
				)
			)
			(place-function-2
				(translate
					(case-upper-lip-inner-offset direction-2)
					shape-2
				)
			)
			(place-function-1
				(translate
					(case-upper-lip-middle-offset xy-offset-1 z-offset-1 direction-1)
					shape-1
				)
			)
			(place-function-2
				(translate
					(case-upper-lip-middle-offset xy-offset-2 z-offset-2 direction-2)
					shape-2
				)
			)
			(place-function-1
				(translate
					(case-upper-lip-outer-offset xy-offset-1 z-offset-1 direction-1)
					shape-1
				)
			)
			(place-function-2
				(translate
					(case-upper-lip-outer-offset xy-offset-2 z-offset-2 direction-2)
					shape-2
				)
			)
		)
	)
)

(defn offset-case-upper-lip-shapes
	[
		xy-offset
		z-offset

		place-function-1
		direction-1
		shape-1
		offset-1

		place-function-2
		direction-2
		shape-2
		offset-2
	]
	(hull-triangle-mesh
		(place-function-1 (translate offset-1 shape-1))
		(place-function-2 (translate offset-2 shape-2))
		(place-function-1
			(translate
				offset-1
				(translate
					(case-upper-lip-inner-offset direction-1)
					shape-1
				)
			)
		)
		(place-function-2
			(translate
				offset-2
				(translate
					(case-upper-lip-inner-offset direction-2)
					shape-2
				)
			)
		)
		(place-function-1
			(translate
				offset-1
				(translate
					(case-upper-lip-middle-offset xy-offset z-offset direction-1)
					shape-1
				)
			)
		)
		(place-function-2
			(translate
				offset-2
				(translate
					(case-upper-lip-middle-offset xy-offset z-offset direction-2)
					shape-2
				)
			)
		)
		(place-function-1
			(translate
				offset-1
				(translate
					(case-upper-lip-outer-offset xy-offset z-offset direction-1)
					shape-1
				)
			)
		)
		(place-function-2
			(translate
				offset-2
				(translate
					(case-upper-lip-outer-offset xy-offset z-offset direction-2)
					shape-2
				)
			)
		)
	)
)

(defn case-enclosed-lip-shapes
	(
		[
			xy-offset
			z-offset

			place-function-1
			direction-1
			shape-1

			place-function-2
			direction-2
			shape-2
		]
		(case-upper-lip-shapes
			xy-offset
			z-offset

			(fn [shape]
				(place-function-1
					(translate
						(let
							[
								[_ _ z]
									(case-upper-lip-outer-offset
										xy-offset
										z-offset
										direction-1
									)
							]
							[0 0 (* z 2)]
						)
						(mirror [0 0 -1] shape)
					)
				)
			)
			direction-1
			shape-1

			(fn [shape]
				(place-function-2
					(translate
						(let
							[
								[_ _ z]
									(case-upper-lip-outer-offset
										xy-offset
										z-offset
										direction-2
									)
							]
							[0 0 (* z 2)]
						)
						(mirror [0 0 -1] shape)
					)
				)
			)
			direction-2
			shape-2
		)
	)
	(
		[
			xy-offset-1
			z-offset-1

			place-function-1
			direction-1
			shape-1

			xy-offset-2
			z-offset-2

			place-function-2
			direction-2
			shape-2
		]
		(case-upper-lip-shapes
			xy-offset-1
			z-offset-1

			(fn [shape]
				(place-function-1
					(translate
						(let
							[
								[_ _ z]
									(case-upper-lip-outer-offset
										xy-offset-1
										z-offset-1
										direction-1
									)
							]
							[0 0 (* z 2)]
						)
						(mirror [0 0 -1] shape)
					)
				)
			)
			direction-1
			shape-1

			xy-offset-2
			z-offset-2
			(fn [shape]
				(place-function-2
					(translate
						(let
							[
								[_ _ z]
									(case-upper-lip-outer-offset
										xy-offset-2
										z-offset-2
										direction-2
									)
							]
							[0 0 (* z 2)]
						)
						(mirror [0 0 -1] shape)
					)
				)
			)
			direction-2
			shape-2
		)
	)
)

(defn case-upper-and-enclosed-lip-shapes
	(
		[
			xy-offset
			z-offset

			place-function-1
			direction-1
			shape-1

			place-function-2
			direction-2
			shape-2
		]
		(union
			(case-upper-lip-shapes
				(/ xy-offset 2)
				(/ z-offset 2)

				place-function-1
				direction-1
				shape-1

				place-function-2
				direction-2
				shape-2
			)
			(case-enclosed-lip-shapes
				(/ xy-offset 2)
				(/ z-offset 2)

				place-function-1
				direction-1
				shape-1

				place-function-2
				direction-2
				shape-2
			)
		)
	)
	(
		[
			xy-offset-1
			z-offset-1

			place-function-1
			direction-1
			shape-1

			xy-offset-2
			z-offset-2

			place-function-2
			direction-2
			shape-2
		]
		(union
			(case-upper-lip-shapes
				(/ xy-offset-1 2)
				(/ z-offset-1 2)

				place-function-1
				direction-1
				shape-1

				(/ xy-offset-2 2)
				(/ z-offset-2 2)

				place-function-2
				direction-2
				shape-2
			)
			(case-enclosed-lip-shapes
				(/ xy-offset-1 2)
				(/ z-offset-1 2)

				place-function-1
				direction-1
				shape-1

				(/ xy-offset-2 2)
				(/ z-offset-2 2)

				place-function-2
				direction-2
				shape-2
			)
		)
	)
)

(defn wall-and-case-upper-lip-shapes
	(
		[
			xy-offset
			z-offset

			place-function-1
			direction-1
			shape-1

			place-function-2
			direction-2
			shape-2
		]
		(union
			(case-upper-lip-shapes
				xy-offset
				z-offset

				place-function-1
				direction-1
				shape-1

				place-function-2
				direction-2
				shape-2
			)
			(hull-to-ground
				(place-function-1
					(translate
						(case-upper-lip-outer-offset xy-offset z-offset direction-1)
						shape-1
					)
				)
				(place-function-1
					(translate
						(case-upper-lip-middle-offset xy-offset z-offset direction-1)
						shape-1
					)
				)
				(place-function-2
					(translate
						(case-upper-lip-outer-offset xy-offset z-offset direction-2)
						shape-2
					)
				)
				(place-function-2
					(translate
						(case-upper-lip-middle-offset xy-offset z-offset direction-2)
						shape-2
					)
				)
			)
		)
	)
	(
		[
			xy-offset-1
			z-offset-1
			place-function-1
			direction-1
			shape-1

			xy-offset-2
			z-offset-2
			place-function-2
			direction-2
			shape-2
		]
		(union
			(case-upper-lip-shapes
				xy-offset-1
				z-offset-1
				place-function-1
				direction-1
				shape-1

				xy-offset-2
				z-offset-2
				place-function-2
				direction-2
				shape-2
			)
			(hull-to-ground
				(place-function-1
					(translate
						(case-upper-lip-outer-offset
							xy-offset-1
							z-offset-1
							direction-1
						)
						shape-1
					)
				)
				(place-function-1
					(translate
						(case-upper-lip-middle-offset
							xy-offset-1
							z-offset-1
							direction-1
						)
						shape-1
					)
				)
				(place-function-2
					(translate
						(case-upper-lip-outer-offset
							xy-offset-2
							z-offset-2
							direction-2
						)
						shape-2
					)
				)
				(place-function-2
					(translate
						(case-upper-lip-middle-offset
							xy-offset-2
							z-offset-2
							direction-2
						)
						shape-2
					)
				)
			)
		)
	)
)

(defn wall-and-case-upper-lip-shapes-between-keys
	(
		[
			board
			xy-offset
			z-offset

			column-1
			row-1
			direction-1
			shape-1

			column-2
			row-2
			direction-2
			shape-2
		]
		(wall-and-case-upper-lip-shapes
			xy-offset
			z-offset

			(partial shape-place-at-key board column-1 row-1)
			direction-1
			shape-1

			(partial shape-place-at-key board column-2 row-2)
			direction-2
			shape-2
		)
	)
	(
		[
			board

			xy-offset-1
			z-offset-1

			column-1
			row-1
			direction-1
			shape-1

			xy-offset-2
			z-offset-2

			column-2
			row-2
			direction-2
			shape-2
		]
		(wall-and-case-upper-lip-shapes
			xy-offset-1
			z-offset-1
			(partial shape-place-at-key board column-1 row-1)
			direction-1
			shape-1

			xy-offset-2
			z-offset-2
			(partial shape-place-at-key board column-2 row-2)
			direction-2
			shape-2
		)
	)
)

(defn offset-wall-and-case-upper-lip-shapes-between-keys
	(
		[
			board

			xy-offset
			z-offset

			column-1
			row-1
			direction-1
			shape-1

			column-2
			row-2
			direction-2
			shape-2

			offset
		]
		(wall-and-case-upper-lip-shapes
			xy-offset
			z-offset

			(fn [shape]
				(translate offset (shape-place-at-key board column-1 row-1 shape))
			)
			direction-1
			shape-1

			(fn [shape]
				(translate offset (shape-place-at-key board column-2 row-2 shape))
			)
			direction-2
			shape-2
		)
	)
	(
		[
			board

			xy-offset
			z-offset

			column-1
			row-1
			direction-1
			shape-1
			offset-1

			column-2
			row-2
			direction-2
			shape-2
			offset-2
		]
		(wall-and-case-upper-lip-shapes
			xy-offset
			z-offset

			(fn [shape]
				(translate offset-1 (shape-place-at-key board column-1 row-1 shape))
			)
			direction-1
			shape-1

			(fn [shape]
				(translate offset-2 (shape-place-at-key board column-2 row-2 shape))
			)
			direction-2
			shape-2
		)
	)
	(
		[
			board

			xy-offset-1
			z-offset-1
			column-1
			row-1
			direction-1
			shape-1
			offset-1

			xy-offset-2
			z-offset-2
			column-2
			row-2
			direction-2
			shape-2
			offset-2
		]
		(wall-and-case-upper-lip-shapes
			xy-offset-1
			z-offset-1
			(fn [shape]
				(translate offset-1 (shape-place-at-key board column-1 row-1 shape))
			)
			direction-1
			shape-1

			xy-offset-2
			z-offset-2
			(fn [shape]
				(translate offset-2 (shape-place-at-key board column-2 row-2 shape))
			)
			direction-2
			shape-2
		)
	)
)

(def thumb-cluster-south-east-keyboard-depth-offset
	(let
		[
			[_tcx _tcy tcz]
				(key-get-position
					:thumb-cluster
					(columns-middle-index :thumb-cluster)
					(rows-middle-index :thumb-cluster)
					[0 0 0]
				)

			[_bx _by bz]
				(key-get-position
					:main
					(dec (columns-last-index :main))
					0
					[0 0 0]
				)
		]
		(-
			tcz
			bz
			(/
				(key-outer-height
					:thumb-cluster
					(columns-middle-index :thumb-cluster)
					(rows-middle-index :thumb-cluster)
				)
				1.9
			)
		)
	)
)

(def thumb-cluster-south-east-keyboard-height-offset
	(let
		[
			[_tcx tcy _tcz]
				(key-get-position
					:thumb-cluster
					(columns-middle-index :thumb-cluster)
					(rows-middle-index :thumb-cluster)
					[0 0 0]
				)

			[_bx by _bz]
				(key-get-position
					:main
					(dec (columns-last-index :main))
					0
					[0 0 0]
				)
		]
		(- by tcy)
	)
)

(def case-walls
	(let
		[
			main-rows-count (rows-count :main)
			main-rows-last-index (rows-last-index :main)
			main-columns-last-index (columns-last-index :main)
			main-columns-count (columns-count :main)
			main-columns-index-list (columns-index-list :main)
			main-rows-index-list (rows-index-list :main)
		]
		(union
			;; North and South Wall
			(for
				[x main-columns-index-list]
				;; TODO: Account for (get-key-status ...)
				(union
					(when (not (= (key-status :main x 0) :void-no-walls))
						(offset-wall-and-case-upper-lip-shapes-between-keys
							:main
							0;;(* wall-xy-offset 2)
							(* wall-z-offset 2)
							x
							0
							:south
							(shape-place-at-key-sockets-relative
								:main
								x
								0
								:bottom-left-corner
								key-socket-centered-location-dot
							)

							x
							0
							:south
							(shape-place-at-key-sockets-relative
								:main
								x
								0
								:bottom-right-corner
								key-socket-centered-location-dot
							)
							[
								0
								thumb-cluster-south-east-keyboard-height-offset
								thumb-cluster-south-east-keyboard-depth-offset
							]
						)
					)
					(when (not (= (key-status :main x 0) :void-no-walls))
						(hull-triangle-mesh
							;; FIXME: it's a mess, but here should be the palm rest
							(shape-place-at-key-sockets-absolute
								:main
								x
								0
								:bottom-left-corner
								key-socket-centered-location-dot
							)
							(translate
								[
									0
									thumb-cluster-south-east-keyboard-height-offset
									thumb-cluster-south-east-keyboard-depth-offset
								]
								(shape-place-at-key-sockets-absolute
									:main
									x
									0
									:bottom-left-corner
									key-socket-centered-location-dot
								)
							)
							(shape-place-at-key-sockets-absolute
								:main
								x
								0
								:bottom-right-corner
								key-socket-centered-location-dot
							)
							(translate
								[
									0
									thumb-cluster-south-east-keyboard-height-offset
									thumb-cluster-south-east-keyboard-depth-offset
								]
								(shape-place-at-key-sockets-absolute
									:main
									x
									0
									:bottom-right-corner
									key-socket-centered-location-dot
								)
							)
							(when (not (= (key-status :main (+ x 1) 0) :void-no-walls))
								(shape-place-at-key-sockets-absolute
									:main
									(+ x 1)
									0
									:bottom-left-corner
									key-socket-centered-location-dot
								)
							)
							(when (not (= (key-status :main (+ x 1) 0) :void-no-walls))
								(translate
									[
										0
										thumb-cluster-south-east-keyboard-height-offset
										thumb-cluster-south-east-keyboard-depth-offset
									]
									(shape-place-at-key-sockets-absolute
										:main
										(+ x 1)
										0
										:bottom-left-corner
										key-socket-centered-location-dot
									)
								)
							)
						)
					)
					(when
						(not
							(=
								(key-status :main x main-rows-last-index)
								:void-no-walls
							)
						)
						(wall-and-case-upper-lip-shapes-between-keys
							:main
							wall-xy-offset
							wall-z-offset

							x
							main-rows-last-index
							:north
							(shape-place-at-key-sockets-relative
								:main
								x
								main-rows-last-index
								:top-left-corner
								key-socket-centered-location-dot
							)

							x
							main-rows-last-index
							:north
							(shape-place-at-key-sockets-relative
								:main
								x
								main-rows-last-index
								:top-right-corner
								key-socket-centered-location-dot
							)
						)
					)
				)
			)
			(for
				[x (range 1 main-columns-count)]
				;; TODO: Account for (get-key-status ...)
				(union
					(when (not (== x (dec main-columns-count)))
						(offset-wall-and-case-upper-lip-shapes-between-keys
							:main
							0;;(* wall-xy-offset 2)
							(* wall-z-offset 2)

							x
							0
							:south
							(shape-place-at-key-sockets-relative
								:main
								x
								0
								:bottom-left-corner
								key-socket-centered-location-dot
							)

							(dec x)
							0
							:south
							(shape-place-at-key-sockets-relative
								:main
								(dec x)
								0
								:bottom-right-corner
								key-socket-centered-location-dot
							)
							[
								0
								thumb-cluster-south-east-keyboard-height-offset
								thumb-cluster-south-east-keyboard-depth-offset
							]
						)
					)
					(wall-and-case-upper-lip-shapes-between-keys
						:main
						wall-xy-offset
						wall-z-offset

						x
						main-rows-last-index
						:north
						(shape-place-at-key-sockets-relative
							:main
							x
							main-rows-last-index
							:top-left-corner
							key-socket-centered-location-dot
						)

						(dec x)
						main-rows-last-index
						:north
						(shape-place-at-key-sockets-relative
							:main
							(dec x)
							main-rows-last-index
							:top-right-corner
							key-socket-centered-location-dot
						)
					)
				)
			)
			;; West and East Wall
			(for
				[y main-rows-index-list]
				;; TODO: Account for (get-key-status ...)
				(union
					(wall-and-case-upper-lip-shapes-between-keys
						:main
						wall-xy-offset
						wall-z-offset

						0
						y
						:west
						(shape-place-at-key-sockets-relative
							:main
							0
							y
							:top-left-corner
							key-socket-centered-location-dot
						)

						0
						y
						:west
						(shape-place-at-key-sockets-relative
							:main
							0
							y
							:bottom-left-corner
							key-socket-centered-location-dot
						)
					)
					(when
						(not
							(=
								(key-status :main main-columns-last-index y)
								:void-no-walls
							)
						)
						(wall-and-case-upper-lip-shapes-between-keys
							:main
							wall-xy-offset
							wall-z-offset

							main-columns-last-index
							y
							:east
							(shape-place-at-key-sockets-relative
								:main
								main-columns-last-index
								y
								:top-right-corner
								key-socket-centered-location-dot
							)

							main-columns-last-index
							y
							:east
							(shape-place-at-key-sockets-relative
								:main
								main-columns-last-index
								y
								:bottom-right-corner
								key-socket-centered-location-dot
							)
						)
					)
				)
			)
			(for
				[y (range 1 main-rows-count)]
				;; TODO: Account for (get-key-status ...)
				(union
					(wall-and-case-upper-lip-shapes-between-keys
						:main
						wall-xy-offset
						wall-z-offset

						0
						y
						:west
						(shape-place-at-key-sockets-relative
							:main
							0
							y
							:bottom-left-corner
							key-socket-centered-location-dot
						)

						0
						(dec y)
						:west
						(shape-place-at-key-sockets-relative
							:main
							0
							(dec y)
							:top-left-corner
							key-socket-centered-location-dot
						)
					)
					(when
						(not
							(=
								(key-status :main main-columns-last-index y)
								:void-no-walls
							)
						)
						(wall-and-case-upper-lip-shapes-between-keys
							:main
							wall-xy-offset
							wall-z-offset

							main-columns-last-index
							y
							:east
							(shape-place-at-key-sockets-relative
								:main
								main-columns-last-index
								y
								:bottom-right-corner
								key-socket-centered-location-dot
							)

							main-columns-last-index
							(dec y)
							:east
							(shape-place-at-key-sockets-relative
								:main
								main-columns-last-index
								(dec y)
								:top-right-corner
								key-socket-centered-location-dot
							)
						)
					)
				)
			)
			;; Not quite corners. This hacky approximation makes it look like they
			;; are here, but even though I coded it, I can't follow. The fact that
			;; they rely on out-of-bounds indices doesn't help. Offsets applied to
			;; border keys aren't reflected as a result.
			;; FIXME: need a proper version of this.
			(wall-and-case-upper-lip-shapes-between-keys
				:main
				wall-xy-offset
				wall-z-offset

				main-columns-last-index
				main-rows-last-index
				:north
				(shape-place-at-key-sockets-relative
					:main
					columns-last-index
					rows-last-index
					:top-right-corner
					key-socket-centered-location-dot
				)

				main-columns-last-index
				main-rows-last-index
				:east
				(shape-place-at-key-sockets-relative
					:main
					main-columns-last-index
					main-rows-last-index
					:top-right-corner
					key-socket-centered-location-dot
				)
			)
			(wall-and-case-upper-lip-shapes-between-keys
				:main
				wall-xy-offset
				wall-z-offset

				0
				main-rows-last-index
				:north
				(shape-place-at-key-sockets-relative
					:main
					0
					main-rows-last-index
					:top-left-corner
					key-socket-centered-location-dot
				)

				0
				main-rows-last-index
				:west
				(shape-place-at-key-sockets-relative
					:main
					0
					main-rows-last-index
					:top-left-corner
					key-socket-centered-location-dot
				)
			)
			(offset-wall-and-case-upper-lip-shapes-between-keys
				:main
				0;;(* wall-xy-offset 2)
				(* wall-z-offset 2)

				0
				0
				:south
				(shape-place-at-key-sockets-relative
					:main
					0
					0
					:bottom-left-corner
					key-socket-centered-location-dot
				)

				0
				0
				:west
				(shape-place-at-key-sockets-relative
					:main
					0
					0
					:bottom-left-corner
					key-socket-centered-location-dot
				)
				[
					0
					thumb-cluster-south-east-keyboard-height-offset
					thumb-cluster-south-east-keyboard-depth-offset
				]
			)
			(offset-wall-and-case-upper-lip-shapes-between-keys
				:main
				0;;(* wall-xy-offset 2)
				(* wall-z-offset 2)

				(dec main-columns-last-index)
				0
				:south
				(shape-place-at-key-sockets-relative
					:main
					main-columns-last-index
					0
					:bottom-right-corner
					key-socket-centered-location-dot
				)

				(dec main-columns-last-index)
				0
				:east
				(shape-place-at-key-sockets-relative
					:main
					(dec main-columns-last-index)
					0
					:bottom-right-corner
					key-socket-centered-location-dot
				)
				[
					0
					thumb-cluster-south-east-keyboard-height-offset
					thumb-cluster-south-east-keyboard-depth-offset
				]
			)
			(offset-wall-and-case-upper-lip-shapes-between-keys
				:main
				wall-xy-offset
				wall-z-offset

				0
				0
				:west
				(shape-place-at-key-sockets-relative
					:main
					0
					0
					:bottom-left-corner
					key-socket-centered-location-dot
				)
				[
					0
					0
					0
				]

				0;;(* wall-xy-offset 2)
				(* wall-z-offset 2)
				0
				0
				:west
				(shape-place-at-key-sockets-relative
					:main
					0
					0
					:bottom-left-corner
					key-socket-centered-location-dot
				)
				[
					0
					thumb-cluster-south-east-keyboard-height-offset
					thumb-cluster-south-east-keyboard-depth-offset
				]
			)
		)
	)
)

(def thumb-cluster-case-walls
	(let
		[
			thumb-cluster-columns-middle-index (columns-middle-index :thumb-cluster)
			thumb-cluster-rows-last-index (rows-last-index :thumb-cluster)
		]
		(union
			(for
				[x (columns-index-list :thumb-cluster)]
				;; TODO: Account for (get-key-status ...)
				(union
					(let
						[
							lip-multiplier-a (if (== x 0) 1 1)
							lip-multiplier-b (if (== (dec x) 0) 1 1)
						]
						(union
							;; south lip
							(if (>= x thumb-cluster-columns-middle-index)
								(case-upper-and-enclosed-lip-shapes
									(* lip-multiplier-a wall-xy-offset)
									(* lip-multiplier-a wall-z-offset)

									(partial shape-place-at-key :thumb-cluster x 0)
									:south
									(shape-place-at-key-sockets-relative
										:thumb-cluster
										x
										0
										:bottom-left-corner
										key-socket-centered-location-dot
									)

									(partial shape-place-at-key :thumb-cluster x 0)
									:south
									(shape-place-at-key-sockets-relative
										:thumb-cluster
										x
										0
										:bottom-right-corner
										key-socket-centered-location-dot
									)
								)
								(case-upper-and-enclosed-lip-shapes
									(* lip-multiplier-a wall-xy-offset)
									(* lip-multiplier-a wall-z-offset)

									(partial shape-place-at-key :thumb-cluster x 0)
									:south
									(shape-place-at-key-sockets-relative
										:thumb-cluster
										x
										0
										:bottom-left-corner
										key-socket-centered-location-dot
									)

									(partial shape-place-at-key :thumb-cluster x 0)
									:south
									(shape-place-at-key-sockets-relative
										:thumb-cluster
										x
										0
										:bottom-right-corner
										key-socket-centered-location-dot
									)
								)
							)
							(when (not (= (key-status :thumb-cluster (dec x) 0) :void))
								(case-upper-and-enclosed-lip-shapes
									(* lip-multiplier-b wall-xy-offset)
									(* lip-multiplier-b wall-z-offset)

									(partial shape-place-at-key :thumb-cluster (dec x) 0)
									:south
									(shape-place-at-key-sockets-relative
										:thumb-cluster
										(dec x)
										0
										:bottom-right-corner
										key-socket-centered-location-dot
									)

									(* lip-multiplier-a wall-xy-offset)
									(* lip-multiplier-a wall-z-offset)
									(partial shape-place-at-key :thumb-cluster x 0)
									:south
									(shape-place-at-key-sockets-relative
										:thumb-cluster
										x
										0
										:bottom-left-corner
										key-socket-centered-location-dot
									)
								)
							)
						)
					)
					;; north lip
					(case-upper-and-enclosed-lip-shapes
						wall-xy-offset
						wall-z-offset

						(partial
							shape-place-at-key
							:thumb-cluster
							x
							thumb-cluster-rows-last-index
						)
						:north
						(shape-place-at-key-sockets-relative
							:thumb-cluster
							x
							thumb-cluster-rows-last-index
							:top-left-corner
							key-socket-centered-location-dot
						)

						(partial
							shape-place-at-key
							:thumb-cluster
							x
							thumb-cluster-rows-last-index
						)
						:north
						(shape-place-at-key-sockets-relative
							:thumb-cluster
							x
							thumb-cluster-rows-last-index
							:top-right-corner
							key-socket-centered-location-dot
						)
					)
					(when
						(not
							(=
								(key-status
									:thumb-cluster
									(dec x)
									thumb-cluster-rows-last-index
								)
								:void
							)
						)
						(case-upper-and-enclosed-lip-shapes
							wall-xy-offset
							wall-z-offset

							(partial
								shape-place-at-key
								:thumb-cluster
								(dec x)
								thumb-cluster-rows-last-index
							)
							:north
							(shape-place-at-key-sockets-relative
								:thumb-cluster
								(dec x)
								thumb-cluster-rows-last-index
								:top-right-corner
								key-socket-centered-location-dot
							)

							(partial
								shape-place-at-key
								:thumb-cluster
								x
								thumb-cluster-rows-last-index
							)
							:north
							(shape-place-at-key-sockets-relative
								:thumb-cluster
								x
								thumb-cluster-rows-last-index
								:top-left-corner
								key-socket-centered-location-dot
							)
						)
					)
				)
			)
			(for
				[y (rows-index-list :thumb-cluster)]
				;; TODO: Account for (get-key-status ...)
				(union
					;; lip on "left" side
					(case-upper-and-enclosed-lip-shapes
						wall-xy-offset
						wall-z-offset

						(partial shape-place-at-key :thumb-cluster 0 y)
						:west
						(shape-place-at-key-sockets-relative
							:thumb-cluster
							0
							y
							:top-left-corner
							key-socket-centered-location-dot
						)

						(partial shape-place-at-key :thumb-cluster 0 y)
						:west
						(shape-place-at-key-sockets-relative
							:thumb-cluster
							0
							y
							:bottom-left-corner
							key-socket-centered-location-dot
						)
					)
					(when (not (= (key-status :thumb-cluster 0 (dec y)) :void))
						(case-upper-and-enclosed-lip-shapes
							wall-xy-offset
							wall-z-offset

							(partial shape-place-at-key :thumb-cluster 0 (dec y))
							:west
							(shape-place-at-key-sockets-relative
								:thumb-cluster
								0
								(dec y)
								:top-left-corner
								key-socket-centered-location-dot
							)

							(partial shape-place-at-key :thumb-cluster 0 y)
							:west
							(shape-place-at-key-sockets-relative
								:thumb-cluster
								0
								y
								:bottom-left-corner
								key-socket-centered-location-dot
							)
						)
					)
				)
			)
			(case-upper-and-enclosed-lip-shapes
				wall-xy-offset
				wall-z-offset

				(partial shape-place-at-key :thumb-cluster 0 0)
				:west
				(shape-place-at-key-sockets-relative
					:thumb-cluster
					0
					0
					:bottom-left-corner
					key-socket-centered-location-dot
				)

				(partial shape-place-at-key :thumb-cluster 0 0)
				:south
				(shape-place-at-key-sockets-relative
					:thumb-cluster
					0
					0
					:bottom-left-corner
					key-socket-centered-location-dot
				)
			)
			(case-upper-and-enclosed-lip-shapes
				wall-xy-offset
				wall-z-offset

				(partial
					shape-place-at-key
					:thumb-cluster
					0
					thumb-cluster-rows-last-index
				)
				:west
				(shape-place-at-key-sockets-relative
					:thumb-cluster
					0
					thumb-cluster-rows-last-index
					:top-left-corner
					key-socket-centered-location-dot
				)

				(partial
					shape-place-at-key
					:thumb-cluster
					0
					thumb-cluster-rows-last-index
				)
				:north
				(shape-place-at-key-sockets-relative
					:thumb-cluster
					0
					thumb-cluster-rows-last-index
					:top-left-corner
					key-socket-centered-location-dot
				)
			)
		)
	)
)

(def thumb-cluster-to-keyboard-connecting-shape
	(let
		[
			main-rows-middle-index (rows-middle-index :main)
			main-columns-last-index (columns-last-index :main)
			thumb-cluster-columns-last-index (columns-last-index :thumb-cluster)
			thumb-cluster-rows-last-index (rows-last-index :thumb-cluster)
		]
		(union
			(hull-to-ground
				(key-socket-place-absolute-dot
					:thumb-cluster
					thumb-cluster-columns-last-index
					0
					:top-right-corner
				)
				(key-socket-place-absolute-dot
					:thumb-cluster
					thumb-cluster-columns-last-index
					0
					:bottom-right-corner
				)
			)
			(hull-to-ground
				(case-upper-lip-shapes
					(* 4 wall-xy-offset)
					(* 2 wall-z-offset)

					(partial
						shape-place-at-key
						:thumb-cluster
						thumb-cluster-columns-last-index
						0
					)
					:south
					(shape-place-at-key-sockets-relative
						:thumb-cluster
						thumb-cluster-columns-last-index
						0
						:bottom-left-corner
						key-socket-centered-location-dot
					)

					(partial shape-place-at-key
						:thumb-cluster
						thumb-cluster-columns-last-index
						0
					)
					:south
					(shape-place-at-key-sockets-relative
						:thumb-cluster
						thumb-cluster-columns-last-index
						0
						:bottom-right-corner
						key-socket-centered-location-dot
					)
				)
			)
			(hull-triangle-mesh
				(shape-place-at-key-sockets-absolute
					:thumb-cluster
					thumb-cluster-columns-last-index
					thumb-cluster-rows-last-index
					:top-right-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					main-rows-middle-index
					:bottom-right-corner
					(rotate (/ pi 2) [0 1 0] key-socket-centered-location-dot)
				)
				(shape-place-at-key-sockets-absolute
					:thumb-cluster
					thumb-cluster-columns-last-index
					thumb-cluster-rows-last-index
					:bottom-right-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					(dec main-rows-middle-index)
					:top-right-corner
					(rotate (/ pi 2) [0 1 0] key-socket-centered-location-dot)
				)
				(shape-place-at-key-sockets-absolute
					:thumb-cluster
					thumb-cluster-columns-last-index
					(dec thumb-cluster-rows-last-index)
					:top-right-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					(dec main-rows-middle-index)
					:bottom-right-corner
					(rotate (/ pi 2) [0 1 0] key-socket-centered-location-dot)
				)
				(shape-place-at-key-sockets-absolute
					:thumb-cluster
					thumb-cluster-columns-last-index
					(dec thumb-cluster-rows-last-index)
					:bottom-right-corner
					key-socket-centered-location-dot
				)
			)
			(case-upper-and-enclosed-lip-shapes
				wall-xy-offset
				wall-z-offset

				(partial
					shape-place-at-key
					:thumb-cluster
					thumb-cluster-columns-last-index
					thumb-cluster-rows-last-index
				)
				:north
				(shape-place-at-key-sockets-relative
					:thumb-cluster
					thumb-cluster-columns-last-index
					thumb-cluster-rows-last-index
					:top-right-corner
					key-socket-centered-location-dot
				)

				(partial
					(fn [shape]
						(shape-place-at-key-sockets-absolute
							:main
							main-columns-last-index
							main-rows-middle-index
							:bottom-right-corner
							(translate
								[0 wall-z-offset (* key-sockets-thickness 2)]
								(rotate
									(/ pi 2)
									[0 1 0]
									shape
								)
							)
						)
					)
				)
				:north
				(shape-place-at-key-sockets-relative
					:thumb-cluster
					thumb-cluster-columns-last-index
					thumb-cluster-rows-last-index
					:top-right-corner
					key-socket-centered-location-dot
				)
			)
			(hull-triangle-mesh
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					main-rows-middle-index
					:top-left-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					main-rows-middle-index
					:top-right-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					(+ main-rows-middle-index 1)
					:bottom-left-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					(+ main-rows-middle-index 1)
					:bottom-right-corner
					key-socket-centered-location-dot
				)
			)
			(hull-triangle-mesh
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					main-rows-middle-index
					:top-left-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					(dec main-columns-last-index)
					main-rows-middle-index
					:top-right-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					main-columns-last-index
					(inc main-rows-middle-index)
					:bottom-left-corner
					key-socket-centered-location-dot
				)
				(shape-place-at-key-sockets-absolute
					:main
					(dec main-columns-last-index)
					(inc main-rows-middle-index)
					:bottom-right-corner
					key-socket-centered-location-dot
				)
			)
		)
	)
)

; Offsets for the controller/trrs holder cutout
(def holder-offset
	(case (rows-count :main)
		4 -3.5
		5 (if true 0 -6.5)
		6 (if true 3.2 2.2)
	)
)

(def notch-offset
	(case (rows-count :main)
		4 3.35
		5 0.15
		6 -5.07
	)
)

; Cutout for MCU holder
(def usb-holder-ref
	(key-get-position
		:main
		0
		0
		(map -
			(case-upper-lip-outer-offset wall-xy-offset wall-z-offset :north)
			[0 (/ key-sockets-1u-outer-height 2) 0]
		)
	)
)

(def usb-holder-position
	(map +
		[(+ 18.8 holder-offset) 18.7 1.3]
		[(first usb-holder-ref) (second usb-holder-ref) 1.8]
	)
)

(def usb-holder-space
	(translate
		(map + usb-holder-position [-1.5 (* -1 wall-thickness) 2.1])
		(cube 28.666 30 10.4)
	)
)

(def usb-holder-notch-l
	(translate
		(map + usb-holder-position [-12 (+ 4.4 notch-offset) 2.1])
		(cube 10 1.3 10.4)
	)
)

(def usb-holder-notch-r
	(translate
		(map + usb-holder-position [9 (+ (if true 4.4 6.4) notch-offset) 2.1])
		(cube 10 1.3 10.4)
	)
)

(def model-left
	(difference
		(union
			(key-sockets-all-shapes :main)
			;;(key-caps-all-shapes :main)
			(key-sockets-interconnecting-mesh-shape :main)
			(key-sockets-all-shapes :thumb-cluster)
			(key-sockets-interconnecting-mesh-shape :thumb-cluster)
			thumb-cluster-case-walls
			thumb-cluster-to-keyboard-connecting-shape
			(difference
				case-walls
				usb-holder-space
				usb-holder-notch-l
				usb-holder-notch-r
				;; screw-insert-holes
			)
		)
		(translate [0 0 -20] (cube 350 350 40))
	)
)

;;(spit "things/right.scad" (write-scad model-right))
(try
	(spit "things/left.scad" (write-scad model-left))
	(catch Exception e
		(.printStackTrace e)
	)
)

(spit "things/right.scad" (write-scad (mirror [-1 0 0] model-left)))

;;(spit "things/right-test.scad"
;;	(write-scad
;;		(union model-right thumbcaps-type caps)
;;	)
;;)

(try
	(spit "things/left-plate.scad"
		(write-scad
			(extrude-linear
				{:height 2.6 :center false}
				(project
					;;(difference
						(union
							(key-sockets-all-shapes :main)
							(key-sockets-interconnecting-mesh-shape :main)
							case-walls
						)
						;;(translate [0 0 -10] screw-insert-screw-holes)
					;;)
				)
			)
		)
	)
	(catch Exception e
		(.printStackTrace e)
	)
)

;;(spit "things/right-plate-laser.scad"
;;	(write-scad
;;		(cut
;;			(translate [0 0 -0.1]
;;				(difference
;;					(union case-walls screw-insert-outers)
;;					(translate [0 0 -10] screw-insert-screw-holes)
;;				)
;;			)
;;		)
;;	)
;;)

(defn -main [_dum] 1)  ; dummy to make it easier to batch
