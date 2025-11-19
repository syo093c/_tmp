;;;; Dijkstra Shortest Path TUI - Large Scale Grid

;;; Terminal control
(defun clear-screen ()
  (format t "~c[3J~c[2J~c[H" #\Escape #\Escape #\Escape)
  (finish-output))

(defun move-cursor (row col)
  (format t "~c[~d;~dH" #\Escape row col))

(defun set-rgb (r g b)
  (format t "~c[38;2;~d;~d;~dm" #\Escape r g b))

(defun set-bg-rgb (r g b)
  (format t "~c[48;2;~d;~d;~dm" #\Escape r g b))

(defun reset-color ()
  (format t "~c[0m" #\Escape))

(defun set-bold ()
  (format t "~c[1m" #\Escape))

;;; Configuration
(defvar *grid-size* 32)
(defvar *screen-width* 80)
(defvar *screen-height* 40)

;;; Parse command line arguments
(defun parse-args ()
  (let ((args #+clisp ext:*args*
              #+sbcl (cdr sb-ext:*posix-argv*)
              #-(or clisp sbcl) nil))
    (when (and args (first args))
      (let ((size (parse-integer (first args) :junk-allowed t)))
        (when (and size (> size 0) (<= size 100))
          (setf *grid-size* size))))))

;;; Graph data structure
(defstruct graph-data
  size
  grid-w
  grid-h
  distances
  previous
  visited
  weights)

(defun node-index (x y grid-w)
  (+ x (* y grid-w)))

(defun index-to-xy (idx grid-w)
  (values (mod idx grid-w) (floor idx grid-w)))

(defun create-large-graph ()
  (let* ((w *grid-size*)
         (h *grid-size*)
         (size (* w h))
         (graph (make-graph-data
                 :size size
                 :grid-w w
                 :grid-h h
                 :distances (make-array size :initial-element most-positive-fixnum)
                 :previous (make-array size :initial-element -1)
                 :visited (make-array size :initial-element nil)
                 :weights (make-array (list size 4) :initial-element 0))))

    (dotimes (y h)
      (dotimes (x w)
        (let ((idx (node-index x y w)))
          (when (< x (1- w))
            (setf (aref (graph-data-weights graph) idx 0)
                  (1+ (random 9))))
          (when (< y (1- h))
            (setf (aref (graph-data-weights graph) idx 1)
                  (1+ (random 9))))
          (when (> x 0)
            (setf (aref (graph-data-weights graph) idx 2)
                  (aref (graph-data-weights graph) (node-index (1- x) y w) 0)))
          (when (> y 0)
            (setf (aref (graph-data-weights graph) idx 3)
                  (aref (graph-data-weights graph) (node-index x (1- y) w) 1))))))
    graph))

(defun get-neighbors (graph idx)
  (let* ((w (graph-data-grid-w graph))
         (h (graph-data-grid-h graph))
         (weights (graph-data-weights graph))
         (neighbors nil))
    (multiple-value-bind (x y) (index-to-xy idx w)
      (when (and (< x (1- w)) (> (aref weights idx 0) 0))
        (push (cons (node-index (1+ x) y w) (aref weights idx 0)) neighbors))
      (when (and (< y (1- h)) (> (aref weights idx 1) 0))
        (push (cons (node-index x (1+ y) w) (aref weights idx 1)) neighbors))
      (when (and (> x 0) (> (aref weights idx 2) 0))
        (push (cons (node-index (1- x) y w) (aref weights idx 2)) neighbors))
      (when (and (> y 0) (> (aref weights idx 3) 0))
        (push (cons (node-index x (1- y) w) (aref weights idx 3)) neighbors)))
    neighbors))

;;; Visualization
(defun distance-to-color (dist max-dist)
  (if (= dist most-positive-fixnum)
      (values 30 30 40)
      (let* ((ratio (min 1.0 (/ (float dist) (max 1 max-dist)))))
        (cond
          ((< ratio 0.5)
           (values (round (* 255 (* 2 ratio)))
                   255
                   0))
          (t
           (values 255
                   (round (* 255 (* 2 (- 1.0 ratio))))
                   0))))))

(defun draw-heatmap (graph &optional current-idx path-set)
  (let* ((w (graph-data-grid-w graph))
         (h (graph-data-grid-h graph))
         (distances (graph-data-distances graph))
         (visited (graph-data-visited graph))
         (max-dist 1)
         (use-single-char (> *grid-size* 50)))

    (dotimes (i (graph-data-size graph))
      (when (and (aref visited i)
                 (< (aref distances i) most-positive-fixnum))
        (setf max-dist (max max-dist (aref distances i)))))

    (dotimes (y h)
      (move-cursor (+ 4 y) 3)
      (dotimes (x w)
        (let* ((idx (node-index x y w))
               (dist (aref distances idx))
               (is-visited (aref visited idx))
               (is-current (and current-idx (= idx current-idx)))
               (in-path (and path-set (gethash idx path-set))))
          (cond
            (is-current
             (set-bg-rgb 255 255 255)
             (set-rgb 0 0 0)
             (if use-single-char (format t "@") (format t "@@")))
            (in-path
             (set-bg-rgb 0 255 100)
             (set-rgb 0 0 0)
             (if use-single-char (format t "*") (format t "**")))
            (is-visited
             (multiple-value-bind (r g b) (distance-to-color dist max-dist)
               (set-bg-rgb r g b)
               (set-rgb 0 0 0)
               (if use-single-char (format t " ") (format t "  "))))
            (t
             (set-bg-rgb 30 30 40)
             (set-rgb 60 60 70)
             (if use-single-char (format t "·") (format t "··"))))))))
  (reset-color))

(defun draw-border ()
  (set-rgb 100 100 255)
  (move-cursor 1 1)
  (set-bold)
  (set-rgb 255 200 0)
  (format t "╔══════════════════════════════════════════════════════════════════════╗")
  (move-cursor 2 1)
  (format t "║         DIJKSTRA PATHFINDER - 1024 NODES MEGA GRAPH                 ║")
  (move-cursor 3 1)
  (format t "╚══════════════════════════════════════════════════════════════════════╝")
  (reset-color))

(defun draw-stats (graph visited-count queue-size current-dist)
  (let ((total (graph-data-size graph)))
    (move-cursor 4 70)
    (set-rgb 255 100 255)
    (format t "╔═══════════╗")
    (move-cursor 5 70)
    (format t "║  STATS    ║")
    (move-cursor 6 70)
    (format t "╠═══════════╣")
    (move-cursor 7 70)
    (set-rgb 0 255 255)
    (format t "║ ~4d/~4d ║" visited-count total)
    (move-cursor 8 70)
    (set-rgb 255 200 0)
    (format t "║ Q:~6d ║" queue-size)
    (move-cursor 9 70)
    (set-rgb 0 255 100)
    (format t "║ D:~6d ║" (if (= current-dist most-positive-fixnum) 0 current-dist))
    (move-cursor 10 70)
    (set-rgb 255 100 255)
    (format t "╚═══════════╝")

    (move-cursor 12 70)
    (set-rgb 100 100 100)
    (format t "[")
    (let ((progress (round (* 10 (/ (float visited-count) total)))))
      (set-rgb 0 255 0)
      (dotimes (i progress) (format t "█"))
      (set-rgb 50 50 50)
      (dotimes (i (- 10 progress)) (format t "░")))
    (set-rgb 100 100 100)
    (format t "]"))
  (reset-color))

(defun draw-legend ()
  (move-cursor 14 70)
  (set-rgb 255 255 255)
  (format t "LEGEND:")

  (move-cursor 15 70)
  (set-bg-rgb 30 30 40)
  (format t "  ")
  (reset-color)
  (format t " Unvisited")

  (move-cursor 16 70)
  (set-bg-rgb 0 255 0)
  (format t "  ")
  (reset-color)
  (format t " Near")

  (move-cursor 17 70)
  (set-bg-rgb 255 255 0)
  (format t "  ")
  (reset-color)
  (format t " Medium")

  (move-cursor 18 70)
  (set-bg-rgb 255 0 0)
  (format t "  ")
  (reset-color)
  (format t " Far")

  (move-cursor 19 70)
  (set-bg-rgb 255 255 255)
  (set-rgb 0 0 0)
  (format t "@@")
  (reset-color)
  (format t " Current")

  (move-cursor 20 70)
  (set-bg-rgb 0 255 100)
  (set-rgb 0 0 0)
  (format t "**")
  (reset-color)
  (format t " Path"))

(defun draw-status (message &optional (r 255) (g 255) (b 255))
  (let ((status-row (+ *grid-size* 5)))
    (move-cursor status-row 3)
    (set-rgb 30 30 30)
    (format t "~70a" " ")
    (move-cursor status-row 3)
    (set-rgb r g b)
    (set-bold)
    (format t "▶ ~a" message)
    (reset-color)))

;;; Priority queue
(defstruct pqueue
  items)

(defun pqueue-push (pq priority value)
  (push (cons priority value) (pqueue-items pq)))

(defun pqueue-pop (pq)
  (when (pqueue-items pq)
    (let ((min-item nil)
          (min-priority most-positive-fixnum))
      (dolist (item (pqueue-items pq))
        (when (< (car item) min-priority)
          (setf min-priority (car item))
          (setf min-item item)))
      (setf (pqueue-items pq) (remove min-item (pqueue-items pq) :test #'eq))
      (cdr min-item))))

(defun pqueue-size (pq)
  (length (pqueue-items pq)))

;;; Dijkstra algorithm
(defun dijkstra-large (graph start-idx end-idx)
  (let ((distances (graph-data-distances graph))
        (previous (graph-data-previous graph))
        (visited (graph-data-visited graph))
        (pq (make-pqueue))
        (visited-count 0)
        (frame 0))

    (setf (aref distances start-idx) 0)
    (pqueue-push pq 0 start-idx)

    (clear-screen)
    (draw-border)
    (draw-heatmap graph)
    (draw-stats graph 0 1 0)
    (draw-legend)
    (draw-status "Press ENTER to start pathfinding..." 255 255 0)
    (force-output)
    (read-line)

    (loop while (pqueue-items pq) do
      (let ((current (pqueue-pop pq)))
        (when current
          (unless (aref visited current)
            (setf (aref visited current) t)
            (incf visited-count)

            (when (= current end-idx)
              (show-final-result graph start-idx end-idx)
              (return-from dijkstra-large))

            (let ((refresh-rate 1))
              (when (= (mod visited-count refresh-rate) 0)
                (incf frame)
                (clear-screen)
                (draw-border)
                (draw-heatmap graph current)
                (draw-stats graph visited-count (pqueue-size pq) (aref distances current))
                (draw-legend)
                (draw-status (format nil "Exploring ~d/~d nodes..."
                                    visited-count
                                    (* *grid-size* *grid-size*))
                            255 200 0)
                (finish-output)
                (sleep 0.02)))

            (dolist (neighbor-info (get-neighbors graph current))
              (let* ((neighbor (car neighbor-info))
                     (weight (cdr neighbor-info))
                     (new-dist (+ (aref distances current) weight)))
                (when (< new-dist (aref distances neighbor))
                  (setf (aref distances neighbor) new-dist)
                  (setf (aref previous neighbor) current)
                  (pqueue-push pq new-dist neighbor))))))))

    (show-final-result graph start-idx end-idx)))

(defun show-final-result (graph start-idx end-idx)
  (let ((distances (graph-data-distances graph))
        (previous (graph-data-previous graph))
        (w (graph-data-grid-w graph)))

    (let ((path-set (make-hash-table))
          (path-length 0)
          (node end-idx))
      (loop while (>= node 0) do
        (setf (gethash node path-set) t)
        (incf path-length)
        (setf node (aref previous node)))

      (clear-screen)
      (draw-border)
      (draw-heatmap graph nil path-set)
      (draw-legend)

      (let ((result-row (+ *grid-size* 5)))
        (move-cursor result-row 3)
        (set-rgb 0 255 100)
        (set-bold)
        (multiple-value-bind (sx sy) (index-to-xy start-idx w)
          (multiple-value-bind (ex ey) (index-to-xy end-idx w)
            (format t "▶ (~d,~d) -> (~d,~d) | Distance: ~d | Path nodes: ~d"
                    sx sy ex ey
                    (aref distances end-idx)
                    path-length)))
        (reset-color)

        (move-cursor (1+ result-row) 3)
        (format t "Press ENTER to exit...")
        (force-output)
        (read-line)))))

;;; Main
(defun main ()
  (parse-args)

  (let ((graph (create-large-graph))
        (start-idx 0)
        (end-idx (1- (* *grid-size* *grid-size*))))

    (format t "~c[?25l" #\Escape)
    (unwind-protect
        (dijkstra-large graph start-idx end-idx)
      (progn
        (format t "~c[?25h" #\Escape)
        (move-cursor (+ *grid-size* 8) 1)
        (reset-color)))))

(main)
