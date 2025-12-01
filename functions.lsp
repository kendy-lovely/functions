(ql:quickload :trivial-raw-io)

(defun rangedom (start end)
    (setf *random-state* (make-random-state t))
    (+ start (random (+ 1 (- end start)))))

(defun replace-at (b a n)
    (format t "~a" (progn (loop for i across a
                                for index from n 
                            do (setf (char b index) i)) 
                    b)))

(defun check-coords (a b)
    (not (not (member a b :test #'equalp))))

(defun random-coords (hw &optional (disabled nil check))
    (let ((coords (list (rangedom 0 (1- (second hw))) (rangedom 0 (1- (first hw))))))
        (if check
            (loop while (check-coords coords disabled)
                do (setf coords (list (rangedom 0 (1- (second hw))) (rangedom 0 (1- (first hw))))))
            nil)
        coords))

(defun border-check (hw a)
    (or (check-coords -1 a)
        (= (second hw) (first a))
        (= (first hw) (second a))))

(defun obs-handler (hw disabled)
    (let ((forb disabled)
          (obs '())
          (amount 0))
        (lambda (m &optional n)
            (ecase m
                (:create 
                    (loop repeat n 
                        collect (let ((new-obs (random-coords hw forb)))
                                    (push new-obs obs)
                                    (push new-obs forb)
                                    (incf amount)
                                    new-obs)))
                (:get obs)
                (:delete (setf obs (remove n obs)))
                (:conclude (setf obs (remove-if (lambda (x) (> (count x obs :test #'equal) 1)) obs)))))))

(defun get-grabbed-obs (obs)
    (loop for ob in obs collect (if (not (null (third ob))) (butlast ob))))

(defun grab (hw selected dxdy values)
    (let ((pos (first values)) (target (second values)) (obs (third values)))
        (if (= selected -1)
            (if (check-coords (mapcar #'+ pos dxdy) obs) 
                (let ((select (position (mapcar #'+ pos dxdy) obs :test #'equal)))
                    (setf (nth select obs) (append (nth select obs) (list T)))
                    select)
                selected)
            (if (or (equal target (mapcar #'+ pos dxdy))
                    (border-check hw (mapcar #'+ pos dxdy)))
                selected
                (progn 
                    (setf (nth selected obs) 
                    (remove T (nth selected obs)))
                    -1)))))

(defun level (hw)
    (let* ((pos (random-coords hw))
          (target (random-coords hw (list pos)))
          (obsh (obs-handler hw (list pos target)))
          (dxdy (list 0 0))
          (selected -1))
        (defun obs () (funcall obsh :get))
        (funcall obsh :create (if (evenp (apply #'max hw)) 
                                (+ 4 (apply #'max hw))
                                (+ 5 (apply #'max hw))))
        (lambda (m &optional i)
            (ecase m
                (:control
                        (cond
                            ((eql i #\A) (setf dxdy (list 0 -1)))
                            ((eql i #\D) (setf dxdy (list -1 0)))
                            ((eql i #\B) (setf dxdy (list 0 1)))
                            ((eql i #\C) (setf dxdy (list 1 0)))
                            ((eql i #\z) (progn 
                                            (setf selected (grab hw selected dxdy (list pos target (obs))))
                                            (funcall obsh :conclude)
                                            (if (= selected -1) (setf dxdy (list 0 0)))))
                            (t (setf dxdy (list 0 0))))
                        (let ((new-pos (mapcar #'+ pos dxdy)))
                            (if (not (or (check-coords new-pos (loop for ob in (obs) collect (subseq ob 0 2)))
                                     (border-check hw new-pos)
                                     (and (equal new-pos target) (not (null (obs))))))
                                (setf pos new-pos))
                            (if (not (= selected -1)) 
                                (setf (nth selected (obs)) (append (mapcar #'+ pos dxdy) (list T))))
                            pos))
                (:win (if (equalp target pos) t nil))
                (:values (list pos target (obs)))))))

(defun display (level values hw)
    (let ((disp (loop repeat (first hw) collect (make-list (second hw) :initial-element "⠀")))
          (pos (first values)) (target (second values)) (obs (third values))
          (tarsym-open "◊") (tarsym-closed "◉") (obsym-grabbed "■") (obsym "▨") (possym "☺"))

        (defun coords-to-display (coords symbol) (setf (nth (first coords) (nth (second coords) disp)) symbol))
        (if (null obs)
            (coords-to-display target tarsym-open)
            (coords-to-display target tarsym-closed))
        (loop for ob in obs
            do (if (null (third ob))
                        (if (check-coords ob (get-grabbed-obs obs)) 
                            (coords-to-display ob obsym-grabbed)
                            (coords-to-display ob obsym))
                        (if (not (border-check hw ob))
                            (coords-to-display ob obsym-grabbed))))
        (coords-to-display pos possym)

        (format t "~C[2J" #\Esc)
        (replace-at (format nil "╭~v@{~A~:*~}╮~%" (1+ (* 2 (length (nth 0 disp)))) "─") 
                    (format nil "~a/10" (1+ level)) 
                    2)
        (loop for i in disp
            do (format t "│")
               (format t " ~a" (format nil "~{~a~}" (loop for j in i collect (format nil "~a " j))))
               (format t "│~%"))
        (format t "╰~v@{~A~:*~}╯~%" (1+ (* 2 (length (nth 0 disp)))) "─")))

(defun game ()
    (let ((levels 0))
        (loop while (< levels 10) do
            (let* ((hw (list (rangedom 3 6) (rangedom 3 6)))
                   (game-handler (level hw)))
                (display levels (funcall game-handler :values) hw)
                (finish-output)
                (loop while (not (funcall game-handler :win)) do
                        (format t "Arrow keys to move, Z to pick up and place blocks.~%You clean the room by placing items ontop of eachother.~%Clean all the rooms to win!~%")
                        (funcall game-handler :control (trivial-raw-io:read-char))
                        (display levels (funcall game-handler :values) hw)
                        (finish-output))
                (incf levels 1)))
        (format nil "You Won!")))

(defun play ()
    (loop while t 
        do (format t "~a~%" (game))
           (format t "Play again?~%") (finish-output)
           (trivial-raw-io:read-char)))