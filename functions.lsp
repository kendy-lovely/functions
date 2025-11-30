(ql:quickload :trivial-raw-io)

(defun replace-at (b a n)
    (format t "~a" (progn (loop for i across a
                                for index from n 
                            do (setf (char b index) i)) 
                    b)))

(defun rangedom (start end)
  (setf *random-state* (make-random-state t))
  (+ start (random (+ 1 (- end start)))))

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
                (:delete-duplicates (setf obs (remove-if (lambda (x) (> (count x obs :test #'equal) 1)) obs)))))))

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
                (progn (setf (nth selected obs) (remove T (nth selected obs)))
                       -1)))))

(defun level (hw)
    (let* ((pos (random-coords hw))
          (target (random-coords hw (list pos)))
          (obsh (obs-handler hw (list pos target)))
          (dx 0) (dy 0)
          (selected -1))
        (defun obs () (funcall obsh :get))
        (funcall obsh :create (if (evenp (apply #'max hw)) 
                                (+ 4 (apply #'max hw))
                                (+ 5 (apply #'max hw))))
        (lambda (m &optional i)
            (ecase m
                (:control
                        (cond
                            ((eql i #\A) (setf dx 0 dy -1))
                            ((eql i #\D) (setf dx -1 dy 0))
                            ((eql i #\B) (setf dx 0 dy 1))
                            ((eql i #\C) (setf dx 1 dy 0))
                            ((eql i #\z) (progn 
                                            (setf selected (grab hw selected (list dx dy) (list pos target (obs))))
                                            (funcall obsh :delete-duplicates)
                                            (if (= selected -1) (setf dx 0 dy 0))))
                            (t (setf dx 0 dy 0)))
                        (let ((new-pos (mapcar #'+ pos (list dx dy))))
                            (if (or (check-coords new-pos (loop for ob in (obs) collect (subseq ob 0 2)))
                                    (border-check hw new-pos)
                                    (and (equal new-pos target) (not (null (obs)))))
                                nil
                                (setf pos new-pos))
                            (if (= selected -1) nil (setf (nth selected (obs)) (append (mapcar #'+ pos (list dx dy)) (list T))))
                            pos))
                (:check-win (if (equalp target pos) 1 0))
                (:values (list pos target (obs)))))))

(defun display (level values hw)
    (let ((disp (loop repeat (first hw) collect (make-list (second hw) :initial-element "⠀")))
          (pos (first values)) (target (second values)) (obs (third values))
          (tarsym-open "◊") (tarsym-closed "◉") (obsym-grabbed "■") (obsym "▨") (playersym "☺"))
        (if (null obs)
            (setf (nth (first target) (nth (second target) disp)) tarsym-open)
            (setf (nth (first target) (nth (second target) disp)) tarsym-closed))
        (loop for ob in obs
            do (if (null (third ob))
                        (if (check-coords ob (get-grabbed-obs obs)) 
                            (setf (nth (first ob) (nth (second ob) disp)) obsym-grabbed)
                            (setf (nth (first ob) (nth (second ob) disp)) obsym))
                        (if (or (= (first hw) (second ob))
                                (= (second hw) (first ob)) 
                                (check-coords -1 ob))
                            nil 
                            (setf (nth (first ob) (nth (second ob) disp)) obsym-grabbed))))
        (setf (nth (first pos) (nth (second pos) disp)) playersym)
        (format t "~C[2J" #\Esc)
        (replace-at (format nil "╭~v@{~A~:*~}╮~%" (1+ (* 2 (length (nth 0 disp)))) "─") (format nil "~a/10" (1+ level)) 2)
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
                (funcall game-handler :control 'F)
                (display levels (funcall game-handler :values) hw)
                (finish-output)
                (loop while (not (= (funcall game-handler :check-win) 1)) do
                        (format t "Arrow keys to move, Z to pick up and place blocks.~%You destroy blocks by placing them ontop of eachother.~%Destroy all the blocks to pass!~%")
                        (funcall game-handler :control (trivial-raw-io:read-char))
                        (display levels (funcall game-handler :values) hw)
                        (finish-output))
                (incf levels 1)))
        (format nil "You Won!")))

(defun main ()
    (loop while t 
        do (format t "~a~%" (game))
           (format t "Play again?~%") (finish-output)
           (trivial-raw-io:read-char)))
(main)