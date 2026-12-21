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
(declare thumb-cluster-rows-last-index)
(declare thumb-cluster-columns-last-index)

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

;; Margin between two rows (vertical space between keys).
(defn key-inter-row-margin [column row]
	(cond
		(and (== row (inc rows-middle-index)) (== column 0)) 12
		(and (== row (+ rows-middle-index 2)) (== column 0)) -12
		(and (<= row rows-middle-index) (== column 0)) 8
		(== row rows-last-index) 7
		(and (> row rows-middle-index) (> column 0)) 0
		(< row rows-middle-index) 7.5
		(== column columns-last-index) 6.5
		:else 4.5
	)
)

;; Margin between two columns (horizontal space between keys).
(defn key-inter-column-margin [column row]
	(cond
		(>= row rows-middle-index)
			(*
				(if (== column 0)
					5
					2.5
				)
				(+ 2 (- row rows-middle-index))
			)
		(== column columns-last-index) 6
		:else 2.5
	)
)

(def shell-thickness 4.5)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Main Keyboard Settings (excludes the thumb cluster) ;;;;;;;;;;;;;;;;;;;;;;;;;

;; Total number of rows for the keyboard.
;; Rows are horizontal lines. Higher numbers increase the number of lines.
(def rows-count 6)

;; Total number of columns for the keyboard.
;; Columns are vertical lines. Higher numbers increase the length of lines.
(def columns-count 5)

;; Index (0 based) of the row to be considered as the middle one.
(def rows-middle-index (- rows-count 3))

;; Index (0 based) of the column to be considered as the middle one.
(def columns-middle-index 2)

(def keyboard-center-height 20)

(def keyboard-tenting-angle 0)

;; Base curvature of the columns (rads).
(def columns-base-curvature (/ pi (- 12 6)))

;; Base curvature of the rows (rads).
(def rows-base-curvature 0);;(/ pi 64))

;; Lets you specify conditions for a key to use the 1-5u format.
;; The default example has none.
(defn key-type [column _row]
	(cond
		(= column 99) :s1-5u-horizontal
		:else :s1u
	)
)

;; Lets you specify conditions for a key to exist.
;; The default example removes some keys to give room to the thumb cluster.
;; We might want different levels for this:
;; - It's a socket. :socket
;; - It's filled in. :filled
;; - It's void. :void
;; - It's a void but without walls. :void-no-walls
(defn key-status [column row]
	(cond
		;; Sanity checks:
		(> column columns-last-index) :void-no-walls
		(> row rows-last-index) :void-no-walls
		(< column 0) :void-no-walls
		(< row 0) :void-no-walls

		;; Thumb-cluster side
		(== column columns-last-index)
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

;; Lets you specify specific key offset.
;; The default example has none.
(defn key-offset [column row]
	(cond
		;; impossible cond.
		(and (>= row rows-count) (>= column columns-count)) [0 0 0]

		(== column 0) ;; Pinky. Tough to reach anything.
			(cond
				(== row (inc rows-middle-index)) [0 0 20]
				(== row (+ 2 rows-middle-index)) [0 0 40]
				(== row rows-middle-index) [0 0 10]
				(== row (dec rows-middle-index)) [0 0 5]

				:else [0 0 0]
			)

		(and (>= row rows-middle-index) (== column columns-middle-index))
			(if (== row rows-last-index)
				[0 0 8]
				[0 0 -3]
			)

		(and (== row rows-last-index) (> column 0)) [0 0 10]
		:else [0 0 0]
	)
)

;; Lets you specify specific key rotation (post offset).
;; The default example has none.
(defn key-rotation [column row]
	(cond
		(== column 0) ;; Pinky.
			(case (- rows-middle-index row)
				-1 [(* 0.03 pi) 0 0]
				1 [(* 0.2 pi) 0 0]
				2 [(* 0.25 pi) 0 0]
				:else [0 0 0]
			)

		(== column columns-last-index)
			[0 (* -0.1 pi) 0]

		:else [0 0 0]
	)
)

;; Lets you specify specific key column curvature
;; The default example has none.
(defn key-column-curvature [column row]
	(cond
		(and (== row rows-count) (== column columns-count)) pi ;; impossible cond.

		(== row rows-middle-index) ;; center row is not titled.
			0.0

		;;(and (== column 0) (> row rows-middle-index))
			;;(* 1.2 columns-base-curvature) ;; pinky is shorter

		(== row rows-last-index)
			(* 0.2 columns-base-curvature)

		(and
			(> row rows-middle-index)
			(not (== column columns-last-index))
		)
			(* 0.5 columns-base-curvature)

		(and (>= row rows-middle-index) (== column columns-middle-index))
			(* 0.9 columns-base-curvature) ;; middle finger is longer.

		:else columns-base-curvature
	)
)

;; Lets you specify specific key row curvature
;; The default example has none.
(defn key-row-curvature [column row]
	(cond
		(and (== row rows-count) (== column columns-count)) pi ;; impossible cond.
		:else rows-base-curvature
	)
)

;; Padding around the keyboard's outermost switches to avoid any clipping with
;; the walls.
(def bezel-width 4)
(def bezel-depth 1)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Thumb Cluster Settings ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def thumb-cluster-rows-count 2)
(def thumb-cluster-columns-count 3)
(def thumb-cluster-rows-middle-index 0)
(def thumb-cluster-columns-middle-index 1)
(def thumb-cluster-columns-base-curvature -0.1)
(def thumb-cluster-rows-base-curvature -0.05)

;; Margin between two rows (vertical space between keys).
(defn thumb-cluster-key-inter-row-margin [column row]
	(cond
		(and
			(== column thumb-cluster-columns-middle-index)
			(== row (dec thumb-cluster-columns-last-index))
		)
			6

		:else 2
	)
)

;; Margin between two columns (horizontal space between keys).
(defn thumb-cluster-key-inter-column-margin [_column _row] 2)

(defn thumb-cluster-key-type [column row]
	(if
		(and
			(== row 0)
			(or
				(== column 0)
				(== column thumb-cluster-columns-last-index)
			)
		)
		:s1u ;;:s1-5u-vertical
		:s1u
	)
)

(defn thumb-cluster-key-status [column row]
	(cond
		(> 0 column) :void
		(> 0 row) :void
		(< thumb-cluster-columns-last-index column) :void
		(< thumb-cluster-rows-last-index row) :void
		:else :socket
	)
)

(defn thumb-cluster-key-offset [column row]
	(cond
		(and
			(== row thumb-cluster-rows-last-index)
			(or
				(== column 0)
				(== column thumb-cluster-columns-last-index)
			)
		)
			[0 0 10]
		(== row thumb-cluster-rows-last-index) [0 0 8]
		:else [0 0 0]
	)
)

(defn thumb-cluster-key-rotation [column row]
	(cond
		:else [0 0 0]
	)
)

(defn thumb-cluster-key-column-curvature [_column _row]
	thumb-cluster-columns-base-curvature
)

(defn thumb-cluster-key-row-curvature [_column _row]
	thumb-cluster-rows-base-curvature
)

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
(def rows-last-index (dec rows-count))
(def columns-last-index (dec columns-count))

(def rows-index-list (range 0 rows-count))
(def columns-index-list (range 0 columns-count))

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
	(let*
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

(defn key-outer-height [column row]
	(case (key-type column row)
		:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-height
		:s1-5u-vertical key-sockets-1-5u-vertical-outer-height
		:s1u key-sockets-1u-outer-height
	)
)

(defn key-outer-width [column row]
	(case (key-type column row)
		:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-width
		:s1-5u-vertical key-sockets-1-5u-vertical-outer-width
		:s1u key-sockets-1u-outer-width
	)
)

(defn key-apply-geometry
	[
		translate-fn
		rotate-x-fn
		rotate-y-fn
		rotate-z-fn
		column
		row
		shape
	]
	(let*
		[
			column-range-sign (if (< columns-middle-index column) 1 -1)
			column-parent-relative-indices
				(reverse
					(if (< columns-middle-index column)
						(range 0 (- column columns-middle-index))
						(range 0 (- columns-middle-index column))
					)
				)

			row-range-sign (if (< rows-middle-index row) 1 -1)
			row-parent-relative-indices
				(reverse
					(if (< rows-middle-index row)
						(range 0 (- row rows-middle-index))
						(range 0 (- rows-middle-index row))
					)
				)

			rotations (key-rotation column row)
			rotation-x (nth rotations 0)
			rotation-y (nth rotations 1)
			rotation-z (nth rotations 2)

			adjusted-shape
				(translate-fn
					(key-offset column row)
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
				(if (== rows-middle-index row)
					adjusted-shape
					(translate-fn
						[
							0
							(/
								(*
									(key-outer-height
										column
										rows-middle-index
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
												rows-middle-index
												(* row-range-sign row-parent-relative-index)
											)
									]
									(rotate-x-fn
										(*
											(key-column-curvature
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
															column
															row-parent-absolute-index
														)
														(key-outer-height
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
									(key-column-curvature column row)
									row-range-sign
								)
								(translate-fn
									[
										0
										(*
											(/
												(+
													(key-outer-height column row)
													(key-inter-row-margin column row)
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
				(if (== columns-middle-index column)
					placed-in-column
					(translate-fn
						[
							(/
								(*
									(- column-range-sign)
									(key-outer-width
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
												columns-middle-index
												(*
													column-parent-relative-index
													column-range-sign
												)
											)
									]
									(rotate-y-fn
										(*
											(key-row-curvature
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
																column-parent-absolute-index
																row
															)
															2
														)
														(key-outer-width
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
									(key-row-curvature column row)
									column-range-sign
								)
								(translate-fn
									[
										(*
											(/
												(+
													(key-outer-width
														column
														row
													)
													(key-inter-column-margin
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
		;; Lift to the keyboard's center height.
		(translate-fn
			[0 0 keyboard-center-height]
			;; Apply the keyboard's tenting angle.
			(rotate-y-fn
				keyboard-tenting-angle
				placed-in-column-and-row
			)
		)
	)
)

;; Places a shape at the location of the given key.
(defn shape-place-at-key [column row shape]
	(key-apply-geometry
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
(defn key-get-position [column row position]
	(key-apply-geometry
		(partial map +)
		rotate-around-x
		rotate-around-y
		rotate-around-z
		column
		row
		position
	)
)

(def key-sockets-all-shapes
	(apply union
		(for
			[
				column columns-index-list
				row rows-index-list
				:when (= (key-status column row) :socket)
			]
			(->>
				(case (key-type column row)
					:s1-5u-horizontal key-sockets-1-5u-horizontal-shape
					:s1-5u-vertical key-sockets-1-5u-vertical-shape
					:s1u key-sockets-1u-shape
				)

				(shape-place-at-key column row)
			)
		)
		(for
			[
				column columns-index-list
				row rows-index-list
				:when (= (key-status column row) :filled)
			]
			(->>
				key-socket-1u-filled-shape
				(shape-place-at-key column row)
			)
		)
	)
)

(def key-caps-all-shapes
	(apply union
		(conj
			(for
				[
					column columns-index-list
					row rows-index-list
					:when (= (key-status column row) :socket)
				]
				(->>
					(sa-cap
						(case (key-type column row)
							:s1-5u-horizontal 1.5
							:s1-5u-vertical 1.5
							:s1u 1
						)
					)
					(shape-place-at-key column row)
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

					:s1u [key-sockets-1u-outer-height key-sockets-1u-outer-width]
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

			:bottom-almost-right-corner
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
			column
			row
			location
			shape
			distance
		]
		(shape-place-at-sized-key-sockets-relative
			(key-type column row)
			location
			distance
			shape
		)
	)
	(
		[
			column
			row
			location
			shape
		]
		(shape-place-at-sized-key-sockets-relative
			(key-type column row)
			location
			0
			shape
		)
	)
)

(defn shape-place-at-key-sockets-absolute
	(
		[
			column
			row
			location
			distance
			shape
		]
		(shape-place-at-key
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type column row)
				location
				distance
				shape
			)
		)
	)
	(
		[
			column
			row
			location
			shape
		]
		(shape-place-at-key
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type column row)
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
			column
			row
			location
			distance
		]
		(shape-place-at-key
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type column row)
				location
				distance
				key-socket-centered-location-dot
			)
		)
	)
	(
		[
			column
			row
			location
		]
		(shape-place-at-key
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type column row)
				location
				0
				key-socket-centered-location-dot
			)
		)
	)
)

(defn key-is-not-void? [column row]
	(let
		[
			this-key-status (key-status column row)
		]
		(case this-key-status
			:void false
			:void-no-walls false
			true
		)
	)
)

(def key-sockets-interconnecting-mesh-shape
	(apply
		union
		(concat
			;; Interconnections within a row.
			(for
				[
					column columns-index-list
					row rows-index-list
					:when (key-is-not-void? (dec column) row)
				]
				(hull-triangle-mesh
					(key-socket-place-absolute-dot
						(dec column)
						row
						:top-right-corner
					)
					(key-socket-place-absolute-dot
						column
						row
						:top-left-corner
					)
					(key-socket-place-absolute-dot
						(dec column)
						row
						:bottom-right-corner
					)
					(key-socket-place-absolute-dot
						column
						row
						:bottom-left-corner
					)
				)
			)
			;; Interconnections within a column.
			(for
				[
					column columns-index-list
					row rows-index-list
					:when
						(and
							(key-is-not-void? column (dec row))
							(key-is-not-void? column row)
						)
				]
				(hull-triangle-mesh
					(key-socket-place-absolute-dot
						column
						(dec row)
						:top-left-corner
					)
					(key-socket-place-absolute-dot
						column
						(dec row)
						:top-right-corner
					)
					(key-socket-place-absolute-dot
						column
						row
						:bottom-left-corner
					)
					(key-socket-place-absolute-dot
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
					column columns-index-list
					row rows-index-list
					:when
						(and
							(key-is-not-void? (dec column) (dec row))
							(key-is-not-void? (dec column) row)
							;;(key-is-not-void? column (dec row))
							;;(key-is-not-void? column row)
						)
				]
				(hull-triangle-mesh
					(key-socket-place-absolute-dot
						(dec column)
						(dec row)
						:top-right-corner
					)
					(key-socket-place-absolute-dot
						column
						(dec row)
						:top-left-corner
					)
					(key-socket-place-absolute-dot
						(dec column)
						row
						:bottom-right-corner
					)
					(key-socket-place-absolute-dot
						column
						row
						:bottom-left-corner
					)
				)
			)
		)
	)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; THUMB CLUSTER ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def thumb-cluster-rows-last-index (dec thumb-cluster-rows-count))
(def thumb-cluster-columns-last-index (dec thumb-cluster-columns-count))

(def thumb-cluster-rows-index-list (range 0 thumb-cluster-rows-count))
(def thumb-cluster-columns-index-list (range 0 thumb-cluster-columns-count))

(defn thumb-cluster-key-outer-height [column row]
	(case (thumb-cluster-key-type column row)
		:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-height
		:s1-5u-vertical key-sockets-1-5u-vertical-outer-height
		:s1u key-sockets-1u-outer-height
	)
)

(defn thumb-cluster-key-outer-width [column row]
	(case (thumb-cluster-key-type column row)
		:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-width
		:s1-5u-vertical key-sockets-1-5u-vertical-outer-width
		:s1u key-sockets-1u-outer-width
	)
)

(defn thumb-cluster-key-apply-base-geometry
	[
		translate-fn
		rotate-x-fn
		rotate-y-fn
		rotate-z-fn
		column
		row
		shape
	]
	(let*
		[
			column-range-sign
				(if (< thumb-cluster-columns-middle-index column) 1 -1)

			column-parent-relative-indices
				(reverse
					(if (< thumb-cluster-columns-middle-index column)
						(range 0 (- column thumb-cluster-columns-middle-index))
						(range 0 (- thumb-cluster-columns-middle-index column))
					)
				)

			row-range-sign (if (< thumb-cluster-rows-middle-index row) 1 -1)
			row-parent-relative-indices
				(reverse
					(if (< thumb-cluster-rows-middle-index row)
						(range 0 (- row thumb-cluster-rows-middle-index))
						(range 0 (- thumb-cluster-rows-middle-index row))
					)
				)

			rotations (thumb-cluster-key-rotation column row)
			rotation-x (nth rotations 0)
			rotation-y (nth rotations 1)
			rotation-z (nth rotations 2)

			adjusted-shape
				(translate-fn
					(thumb-cluster-key-offset column row)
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
				(if (== thumb-cluster-rows-middle-index row)
					adjusted-shape
					(translate-fn
						[
							0
							(/
								(*
									(thumb-cluster-key-outer-height
										column
										thumb-cluster-rows-middle-index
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
												thumb-cluster-rows-middle-index
												(* row-range-sign row-parent-relative-index)
											)
									]
									(rotate-x-fn
										(*
											(thumb-cluster-key-column-curvature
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
														(thumb-cluster-key-inter-row-margin
															column
															row-parent-absolute-index
														)
														(thumb-cluster-key-outer-height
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
									(thumb-cluster-key-column-curvature column row)
									row-range-sign
								)
								(translate-fn
									[
										0
										(*
											(/
												(+
													(thumb-cluster-key-outer-height
														column
														row
													)
													(thumb-cluster-key-inter-row-margin
														column
														row
													)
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
				(if (== thumb-cluster-columns-middle-index column)
					placed-in-column
					(translate-fn
						[
							(/
								(*
									(- column-range-sign)
									(thumb-cluster-key-outer-width
										thumb-cluster-columns-middle-index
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
												thumb-cluster-columns-middle-index
												(*
													column-parent-relative-index
													column-range-sign
												)
											)
									]
									(rotate-y-fn
										(*
											(thumb-cluster-key-row-curvature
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
															(thumb-cluster-key-inter-column-margin
																column-parent-absolute-index
																row
															)
															2
														)
														(thumb-cluster-key-outer-width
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
									(thumb-cluster-key-row-curvature column row)
									column-range-sign
								)
								(translate-fn
									[
										(*
											(/
												(+
													(thumb-cluster-key-outer-width
														column
														row
													)
													(thumb-cluster-key-inter-column-margin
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
		placed-in-column-and-row
	)
)

;; Computes the absolute position of a position relative to a key
(defn thumb-cluster-key-get-base-position [column row position]
	(thumb-cluster-key-apply-base-geometry
		(partial map +)
		rotate-around-x
		rotate-around-y
		rotate-around-z
		column
		row
		position
	)
)

(defn thumb-cluster-key-apply-geometry
	[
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
			[top-x _top-y _top-z]
				(thumb-cluster-key-get-base-position
					thumb-cluster-columns-last-index
					0
					[0 0 0]
				)
		]
		(translate-fn
			(key-get-position columns-last-index 1 [0 0 0])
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
									(/ (key-outer-height columns-last-index 0) -2)
									(/
										(+
											(thumb-cluster-key-outer-width
												thumb-cluster-columns-last-index
												0
											)
											top-x
										)
										-1.2
									)
								)
								(+ (/ (key-outer-width columns-last-index 0) 2) -14)
								;; Guessing...
								0;;(+ wall-xy-offset key-sockets-thickness)
							]
							(thumb-cluster-key-apply-base-geometry
								translate-fn
								rotate-x-fn
								rotate-y-fn
								rotate-z-fn
								column
								row
								shape
							)
						)
					)
				)
			)
		)
	)
)

(defn shape-place-at-thumb-cluster-key [column row shape]
	(thumb-cluster-key-apply-geometry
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
(defn thumb-cluster-key-get-position [column row position]
	(thumb-cluster-key-apply-geometry
		(partial map +)
		rotate-around-x
		rotate-around-y
		rotate-around-z
		column
		row
		position
	)
)

(def thumb-cluster-key-sockets-all-shapes
	(apply union
		(for
			[
				column thumb-cluster-columns-index-list
				row thumb-cluster-rows-index-list
				:when (= (thumb-cluster-key-status column row) :socket)
			]
			(->>
				(case (thumb-cluster-key-type column row)
					:s1-5u-horizontal key-sockets-1-5u-horizontal-shape
					:s1-5u-vertical key-sockets-1-5u-vertical-shape
					:s1u key-sockets-1u-shape
				)
				(shape-place-at-thumb-cluster-key column row)
			)
		)
	)
)

(def thumb-cluster-key-caps-all-shapes
	(apply union
		(conj
			(for
				[
					column thumb-cluster-columns-index-list
					row thumb-cluster-rows-index-list
					:when (= (thumb-cluster-key-status column row) :socket)
				]
				(->>
					(sa-cap
						(case (thumb-cluster-key-type column row)
							:s1-5u-horizontal 1.5
							:s1-5u-vertical 1.5
							:s1u 1
						)
					)
					(shape-place-at-thumb-cluster-key column row)
				)
			)
		)
	)
)

(defn shape-place-at-thumb-cluster-key-sockets-relative
	(
		[
			column
			row
			location
			distance
			shape
		]
		(shape-place-at-sized-key-sockets-relative
			(thumb-cluster-key-type column row)
			location
			distance
			shape
		)
	)
	(
		[
			column
			row
			location
			shape
		]
		(shape-place-at-sized-key-sockets-relative
			(thumb-cluster-key-type column row)
			location
			0
			shape
		)
	)
)

(defn shape-place-at-thumb-cluster-key-sockets-absolute
	(
		[
			column
			row
			location
			shape
			distance
		]
		(shape-place-at-thumb-cluster-key
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(key-type column row)
				location
				distance
				shape
			)
		)
	)
	(
		[
			column
			row
			location
			shape
		]
		(shape-place-at-thumb-cluster-key
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(thumb-cluster-key-type column row)
				location
				0
				shape
			)
		)
	)
)

(defn thumb-cluster-key-socket-place-absolute-dot
	(
		[
			column
			row
			location
			distance
		]
		(shape-place-at-thumb-cluster-key
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(thumb-cluster-key-type column row)
				location
				distance
				key-socket-centered-location-dot
			)
		)
	)
	(
		[
			column
			row
			location
		]
		(shape-place-at-thumb-cluster-key
			column
			row
			(shape-place-at-sized-key-sockets-relative
				(thumb-cluster-key-type column row)
				location
				0
				key-socket-centered-location-dot
			)
		)
	)
)

(def thumb-cluster-key-sockets-interconnecting-mesh-shape
	(apply
		union
		(concat
			;; Interconnections within a row.
			(for
				[
					column thumb-cluster-columns-index-list
					row thumb-cluster-rows-index-list
					:when
						(not
							(or
								(= (thumb-cluster-key-status (dec column) row) :void)
								(= (thumb-cluster-key-status column row) :void)
							)
						)
				]
				(hull-triangle-mesh
					(thumb-cluster-key-socket-place-absolute-dot
						(dec column)
						row
						:top-right-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
						column
						row
						:top-left-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
						(dec column)
						row
						:bottom-right-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
						column
						row
						:bottom-left-corner
					)
				)
			)
			;; Interconnections within a column.
			(for
				[
					column thumb-cluster-columns-index-list
					row thumb-cluster-rows-index-list
					:when
						(not
							(or
								(= (thumb-cluster-key-status column (dec row)) :void)
								(= (thumb-cluster-key-status column row) :void)
							)
						)
				]
				(hull-triangle-mesh
					(thumb-cluster-key-socket-place-absolute-dot
						column
						(dec row)
						:top-left-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
						column
						(dec row)
						:top-right-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
						column
						row
						:bottom-left-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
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
					column thumb-cluster-columns-index-list
					row thumb-cluster-rows-index-list
					:when
						(not
							(or
								(=
									(thumb-cluster-key-status (dec column) (dec row))
									:void
								)
								(= (thumb-cluster-key-status (dec column) row) :void)
								(= (thumb-cluster-key-status column (dec row)) :void)
								(= (thumb-cluster-key-status column row) :void)
							)
						)
				]
				(hull-triangle-mesh
					(thumb-cluster-key-socket-place-absolute-dot
						(dec column)
						(dec row)
						:top-right-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
						column
						(dec row)
						:top-left-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
						(dec column)
						row
						:bottom-right-corner
					)
					(thumb-cluster-key-socket-place-absolute-dot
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
(defn key-get-bezel-position [column row direction]
	(let
		[
			;; 0.5 because of centering. It reaches edges.
			[key-x-factor key-y-factor] (direction-to-vector direction 0.5)
			[bezel-x-factor bezel-y-factor] (direction-to-vector direction 1)
		]
		(map
			+
			(key-get-position
				column
				row
				[
					(*
						key-x-factor
						(case (key-type column row)
							:s1-5u-horizontal key-sockets-1-5u-horizontal-outer-width
							:s1-5u-vertical key-sockets-1-5u-vertical-outer-width
							:s1u key-sockets-1u-outer-width
						)
					)
					(*
						key-y-factor
						(case (key-type column row)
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

(defn shape-place-at-key-bezel [column row direction shape]
	(translate (key-get-bezel-position column row direction) shape)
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

			(partial shape-place-at-key column-1 row-1)
			direction-1
			shape-1
			(partial shape-place-at-key column-2 row-2)
			direction-2
			shape-2
		)
	)
	(
		[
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
			(partial shape-place-at-key column-1 row-1)
			direction-1
			shape-1

			xy-offset-2
			z-offset-2
			(partial shape-place-at-key column-2 row-2)
			direction-2
			shape-2
		)
	)
)

(defn offset-wall-and-case-upper-lip-shapes-between-keys
	(
		[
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
				(translate offset (shape-place-at-key column-1 row-1 shape))
			)
			direction-1
			shape-1

			(fn [shape]
				(translate offset (shape-place-at-key column-2 row-2 shape))
			)
			direction-2
			shape-2
		)
	)
	(
		[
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
				(translate offset-1 (shape-place-at-key column-1 row-1 shape))
			)
			direction-1
			shape-1

			(fn [shape]
				(translate offset-2 (shape-place-at-key column-2 row-2 shape))
			)
			direction-2
			shape-2
		)
	)
	(
		[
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
				(translate offset-1 (shape-place-at-key column-1 row-1 shape))
			)
			direction-1
			shape-1

			xy-offset-2
			z-offset-2
			(fn [shape]
				(translate offset-2 (shape-place-at-key column-2 row-2 shape))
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
				(thumb-cluster-key-get-position
					thumb-cluster-columns-middle-index
					thumb-cluster-rows-middle-index
					[0 0 0]
				)

			[_bx _by bz]
				(key-get-position
					(dec columns-last-index)
					0
					[0 0 0]
				)
		]
		(-
			tcz
			bz
			(/
				(thumb-cluster-key-outer-height
					thumb-cluster-columns-middle-index
					thumb-cluster-rows-middle-index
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
				(thumb-cluster-key-get-position
					thumb-cluster-columns-middle-index
					thumb-cluster-rows-middle-index
					[0 0 0]
				)

			[_bx by _bz]
				(key-get-position
					(dec columns-last-index)
					0
					[0 0 0]
				)
		]
		(- by tcy)
	)
)

(def case-walls
	(union
		;; North and South Wall
		(for
			[x columns-index-list]
			;; TODO: Account for (get-key-status ...)
			(union
				(when (not (= (key-status x 0) :void-no-walls))
					(offset-wall-and-case-upper-lip-shapes-between-keys
						0;;(* wall-xy-offset 2)
						(* wall-z-offset 2)
						x
						0
						:south
						(shape-place-at-key-sockets-relative
							x
							0
							:bottom-left-corner
							key-socket-centered-location-dot
						)

						x
						0
						:south
						(shape-place-at-key-sockets-relative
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
				(when (not (= (key-status x 0) :void-no-walls))
					(hull-triangle-mesh
						;; FIXME: it's a mess, but here should be the palm rest
						(shape-place-at-key-sockets-absolute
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
								x
								0
								:bottom-left-corner
								key-socket-centered-location-dot
							)
						)
						(shape-place-at-key-sockets-absolute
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
								x
								0
								:bottom-right-corner
								key-socket-centered-location-dot
							)
						)
						(when (not (= (key-status (+ x 1) 0) :void-no-walls))
							(shape-place-at-key-sockets-absolute
								(+ x 1)
								0
								:bottom-left-corner
								key-socket-centered-location-dot
							)
						)
						(when (not (= (key-status (+ x 1) 0) :void-no-walls))
							(translate
								[
									0
									thumb-cluster-south-east-keyboard-height-offset
									thumb-cluster-south-east-keyboard-depth-offset
								]
								(shape-place-at-key-sockets-absolute
									(+ x 1)
									0
									:bottom-left-corner
									key-socket-centered-location-dot
								)
							)
						)
					)
				)
				(when (not (= (key-status x rows-last-index) :void-no-walls))
					(wall-and-case-upper-lip-shapes-between-keys
						wall-xy-offset
						wall-z-offset

						x
						rows-last-index
						:north
						(shape-place-at-key-sockets-relative
							x
							rows-last-index
							:top-left-corner
							key-socket-centered-location-dot
						)

						x
						rows-last-index
						:north
						(shape-place-at-key-sockets-relative
							x
							rows-last-index
							:top-right-corner
							key-socket-centered-location-dot
						)
					)
				)
			)
		)
		(for
			[x (range 1 columns-count)]
			;; TODO: Account for (get-key-status ...)
			(union
				(when (not (== x (dec columns-count)))
					(offset-wall-and-case-upper-lip-shapes-between-keys
						0;;(* wall-xy-offset 2)
						(* wall-z-offset 2)

						x
						0
						:south
						(shape-place-at-key-sockets-relative
							x
							0
							:bottom-left-corner
							key-socket-centered-location-dot
						)

						(dec x)
						0
						:south
						(shape-place-at-key-sockets-relative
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
					wall-xy-offset
					wall-z-offset

					x
					rows-last-index
					:north
					(shape-place-at-key-sockets-relative
						x
						rows-last-index
						:top-left-corner
						key-socket-centered-location-dot
					)

					(dec x)
					rows-last-index
					:north
					(shape-place-at-key-sockets-relative
						(dec x)
						rows-last-index
						:top-right-corner
						key-socket-centered-location-dot
					)
				)
			)
		)
		;; West and East Wall
		(for
			[y rows-index-list]
			;; TODO: Account for (get-key-status ...)
			(union
				(wall-and-case-upper-lip-shapes-between-keys
					wall-xy-offset
					wall-z-offset

					0
					y
					:west
					(shape-place-at-key-sockets-relative
						0
						y
						:top-left-corner
						key-socket-centered-location-dot
					)

					0
					y
					:west
					(shape-place-at-key-sockets-relative
						0
						y
						:bottom-left-corner
						key-socket-centered-location-dot
					)
				)
				(when (not (= (key-status columns-last-index y) :void-no-walls))
					(wall-and-case-upper-lip-shapes-between-keys
						wall-xy-offset
						wall-z-offset

						columns-last-index
						y
						:east
						(shape-place-at-key-sockets-relative
							columns-last-index
							y
							:top-right-corner
							key-socket-centered-location-dot
						)

						columns-last-index
						y
						:east
						(shape-place-at-key-sockets-relative
							columns-last-index
							y
							:bottom-right-corner
							key-socket-centered-location-dot
						)
					)
				)
			)
		)
		(for
			[y (range 1 rows-count)]
			;; TODO: Account for (get-key-status ...)
			(union
				(wall-and-case-upper-lip-shapes-between-keys
					wall-xy-offset
					wall-z-offset

					0
					y
					:west
					(shape-place-at-key-sockets-relative
						0
						y
						:bottom-left-corner
						key-socket-centered-location-dot
					)

					0
					(dec y)
					:west
					(shape-place-at-key-sockets-relative
						0
						(dec y)
						:top-left-corner
						key-socket-centered-location-dot
					)
				)
				(when (not (= (key-status columns-last-index y) :void-no-walls))
					(wall-and-case-upper-lip-shapes-between-keys
						wall-xy-offset
						wall-z-offset

						columns-last-index
						y
						:east
						(shape-place-at-key-sockets-relative
							columns-last-index
							y
							:bottom-right-corner
							key-socket-centered-location-dot
						)

						columns-last-index
						(dec y)
						:east
						(shape-place-at-key-sockets-relative
							columns-last-index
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
			wall-xy-offset
			wall-z-offset

			columns-last-index
			rows-last-index
			:north
			(shape-place-at-key-sockets-relative
				columns-last-index
				rows-last-index
				:top-right-corner
				key-socket-centered-location-dot
			)

			columns-last-index
			rows-last-index
			:east
			(shape-place-at-key-sockets-relative
				columns-last-index
				rows-last-index
				:top-right-corner
				key-socket-centered-location-dot
			)
		)
		(wall-and-case-upper-lip-shapes-between-keys
			wall-xy-offset
			wall-z-offset

			0
			rows-last-index
			:north
			(shape-place-at-key-sockets-relative
				0
				rows-last-index
				:top-left-corner
				key-socket-centered-location-dot
			)

			0
			rows-last-index
			:west
			(shape-place-at-key-sockets-relative
				0
				rows-last-index
				:top-left-corner
				key-socket-centered-location-dot
			)
		)
		(offset-wall-and-case-upper-lip-shapes-between-keys
			0;;(* wall-xy-offset 2)
			(* wall-z-offset 2)

			0
			0
			:south
			(shape-place-at-key-sockets-relative
				0
				0
				:bottom-left-corner
				key-socket-centered-location-dot
			)

			0
			0
			:west
			(shape-place-at-key-sockets-relative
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
			0;;(* wall-xy-offset 2)
			(* wall-z-offset 2)

			(dec columns-last-index)
			0
			:south
			(shape-place-at-key-sockets-relative
				columns-last-index
				0
				:bottom-right-corner
				key-socket-centered-location-dot
			)

			(dec columns-last-index)
			0
			:east
			(shape-place-at-key-sockets-relative
				(dec columns-last-index)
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
			wall-xy-offset
			wall-z-offset

			0
			0
			:west
			(shape-place-at-key-sockets-relative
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

(def thumb-cluster-case-walls
	(union
		(for
			[x thumb-cluster-columns-index-list]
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

								(partial shape-place-at-thumb-cluster-key x 0)
								:south
								(shape-place-at-thumb-cluster-key-sockets-relative
									x
									0
									:bottom-left-corner
									key-socket-centered-location-dot
								)

								(partial shape-place-at-thumb-cluster-key x 0)
								:south
								(shape-place-at-thumb-cluster-key-sockets-relative
									x
									0
									:bottom-right-corner
									key-socket-centered-location-dot
								)
							)
							(case-upper-and-enclosed-lip-shapes
								(* lip-multiplier-a wall-xy-offset)
								(* lip-multiplier-a wall-z-offset)

								(partial shape-place-at-thumb-cluster-key x 0)
								:south
								(shape-place-at-thumb-cluster-key-sockets-relative
									x
									0
									:bottom-left-corner
									key-socket-centered-location-dot
								)

								(partial shape-place-at-thumb-cluster-key x 0)
								:south
								(shape-place-at-thumb-cluster-key-sockets-relative
									x
									0
									:bottom-right-corner
									key-socket-centered-location-dot
								)
							)
						)
						(when (not (= (thumb-cluster-key-status (dec x) 0) :void))
							(case-upper-and-enclosed-lip-shapes
								(* lip-multiplier-b wall-xy-offset)
								(* lip-multiplier-b wall-z-offset)

								(partial shape-place-at-thumb-cluster-key (dec x) 0)
								:south
								(shape-place-at-thumb-cluster-key-sockets-relative
									(dec x)
									0
									:bottom-right-corner
									key-socket-centered-location-dot
								)

								(* lip-multiplier-a wall-xy-offset)
								(* lip-multiplier-a wall-z-offset)
								(partial shape-place-at-thumb-cluster-key x 0)
								:south
								(shape-place-at-thumb-cluster-key-sockets-relative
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
						shape-place-at-thumb-cluster-key
						x
						thumb-cluster-rows-last-index
					)
					:north
					(shape-place-at-thumb-cluster-key-sockets-relative
						x
						thumb-cluster-rows-last-index
						:top-left-corner
						key-socket-centered-location-dot
					)

					(partial
						shape-place-at-thumb-cluster-key
						x
						thumb-cluster-rows-last-index
					)
					:north
					(shape-place-at-thumb-cluster-key-sockets-relative
						x
						thumb-cluster-rows-last-index
						:top-right-corner
						key-socket-centered-location-dot
					)
				)
				(when
					(not
						(=
							(thumb-cluster-key-status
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
							shape-place-at-thumb-cluster-key
							(dec x)
							thumb-cluster-rows-last-index
						)
						:north
						(shape-place-at-thumb-cluster-key-sockets-relative
							(dec x)
							thumb-cluster-rows-last-index
							:top-right-corner
							key-socket-centered-location-dot
						)

						(partial
							shape-place-at-thumb-cluster-key
							x
							thumb-cluster-rows-last-index
						)
						:north
						(shape-place-at-thumb-cluster-key-sockets-relative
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
			[y thumb-cluster-rows-index-list]
			;; TODO: Account for (get-key-status ...)
			(union
				;; lip on "left" side
				(case-upper-and-enclosed-lip-shapes
					wall-xy-offset
					wall-z-offset

					(partial shape-place-at-thumb-cluster-key 0 y)
					:west
					(shape-place-at-thumb-cluster-key-sockets-relative
						0
						y
						:top-left-corner
						key-socket-centered-location-dot
					)

					(partial shape-place-at-thumb-cluster-key 0 y)
					:west
					(shape-place-at-thumb-cluster-key-sockets-relative
						0
						y
						:bottom-left-corner
						key-socket-centered-location-dot
					)
				)
				(when (not (= (thumb-cluster-key-status 0 (dec y)) :void))
					(case-upper-and-enclosed-lip-shapes
						wall-xy-offset
						wall-z-offset

						(partial shape-place-at-thumb-cluster-key 0 (dec y))
						:west
						(shape-place-at-thumb-cluster-key-sockets-relative
							0
							(dec y)
							:top-left-corner
							key-socket-centered-location-dot
						)

						(partial shape-place-at-thumb-cluster-key 0 y)
						:west
						(shape-place-at-thumb-cluster-key-sockets-relative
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

			(partial shape-place-at-thumb-cluster-key 0 0)
			:west
			(shape-place-at-thumb-cluster-key-sockets-relative
				0
				0
				:bottom-left-corner
				key-socket-centered-location-dot
			)

			(partial shape-place-at-thumb-cluster-key 0 0)
			:south
			(shape-place-at-thumb-cluster-key-sockets-relative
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
				shape-place-at-thumb-cluster-key
				0
				thumb-cluster-rows-last-index
			)
			:west
			(shape-place-at-thumb-cluster-key-sockets-relative
				0
				thumb-cluster-rows-last-index
				:top-left-corner
				key-socket-centered-location-dot
			)

			(partial
				shape-place-at-thumb-cluster-key
				0
				thumb-cluster-rows-last-index
			)
			:north
			(shape-place-at-thumb-cluster-key-sockets-relative
				0
				thumb-cluster-rows-last-index
				:top-left-corner
				key-socket-centered-location-dot
			)
		)
	)
)

(def thumb-cluster-to-keyboard-connecting-shape
	(union
		(hull-to-ground
			(thumb-cluster-key-socket-place-absolute-dot
				thumb-cluster-columns-last-index
				0
				:top-right-corner
			)
			(thumb-cluster-key-socket-place-absolute-dot
				thumb-cluster-columns-last-index
				0
				:bottom-right-corner
			)
		)
		(hull-to-ground
			(case-upper-lip-shapes
				(* 4 wall-xy-offset)
				(* 2 wall-z-offset)

				(partial shape-place-at-thumb-cluster-key
					thumb-cluster-columns-last-index
					0
				)
				:south
				(shape-place-at-thumb-cluster-key-sockets-relative
					thumb-cluster-columns-last-index
					0
					:bottom-left-corner
					key-socket-centered-location-dot
				)

				(partial shape-place-at-thumb-cluster-key
					thumb-cluster-columns-last-index
					0
				)
				:south
				(shape-place-at-thumb-cluster-key-sockets-relative
					thumb-cluster-columns-last-index
					0
					:bottom-right-corner
					key-socket-centered-location-dot
				)
			)
		)
		(hull-triangle-mesh
			(shape-place-at-thumb-cluster-key-sockets-absolute
				thumb-cluster-columns-last-index
				thumb-cluster-rows-last-index
				:top-right-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				columns-last-index
				rows-middle-index
				:bottom-right-corner
				(rotate (/ pi 2) [0 1 0] key-socket-centered-location-dot)
			)
			(shape-place-at-thumb-cluster-key-sockets-absolute
				thumb-cluster-columns-last-index
				thumb-cluster-rows-last-index
				:bottom-right-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				columns-last-index
				(dec rows-middle-index)
				:top-right-corner
				(rotate (/ pi 2) [0 1 0] key-socket-centered-location-dot)
			)
			(shape-place-at-thumb-cluster-key-sockets-absolute
				thumb-cluster-columns-last-index
				(dec thumb-cluster-rows-last-index)
				:top-right-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				columns-last-index
				(dec rows-middle-index)
				:bottom-right-corner
				(rotate (/ pi 2) [0 1 0] key-socket-centered-location-dot)
			)
			(shape-place-at-thumb-cluster-key-sockets-absolute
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
				shape-place-at-thumb-cluster-key
				thumb-cluster-columns-last-index
				thumb-cluster-rows-last-index
			)
			:north
			(shape-place-at-thumb-cluster-key-sockets-relative
				thumb-cluster-columns-last-index
				thumb-cluster-rows-last-index
				:top-right-corner
				key-socket-centered-location-dot
			)

			(partial
				(fn [shape]
					(shape-place-at-key-sockets-absolute
						columns-last-index
						rows-middle-index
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
			(shape-place-at-thumb-cluster-key-sockets-relative
				thumb-cluster-columns-last-index
				thumb-cluster-rows-last-index
				:top-right-corner
				key-socket-centered-location-dot
			)
		)
		(hull-triangle-mesh
			(shape-place-at-key-sockets-absolute
				columns-last-index
				rows-middle-index
				:top-left-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				columns-last-index
				rows-middle-index
				:top-right-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				columns-last-index
				(+ rows-middle-index 1)
				:bottom-left-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				columns-last-index
				(+ rows-middle-index 1)
				:bottom-right-corner
				key-socket-centered-location-dot
			)
		)
		(hull-triangle-mesh
			(shape-place-at-key-sockets-absolute
				columns-last-index
				rows-middle-index
				:top-left-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				(dec columns-last-index)
				rows-middle-index
				:top-right-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				columns-last-index
				(inc rows-middle-index)
				:bottom-left-corner
				key-socket-centered-location-dot
			)
			(shape-place-at-key-sockets-absolute
				(dec columns-last-index)
				(inc rows-middle-index)
				:bottom-right-corner
				key-socket-centered-location-dot
			)
		)
	)
)

; Offsets for the controller/trrs holder cutout
(def holder-offset
  (case rows-count
    4 -3.5
    5 (if true 0 -6.5)
    6 (if true 3.2 2.2)))

(def notch-offset
  (case rows-count
    4 3.35
    5 0.15
    6 -5.07))

; Cutout for MCU holder
(def usb-holder-ref
	(key-get-position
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
			key-sockets-all-shapes
			;;key-caps-all-shapes
			key-sockets-interconnecting-mesh-shape
			thumb-cluster-key-sockets-all-shapes
			thumb-cluster-key-sockets-interconnecting-mesh-shape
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
							key-sockets-all-shapes
							key-sockets-interconnecting-mesh-shape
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
