(define (perform . args)

    ;; ============
    ;; Split String
    ;; ============
    (define (split-string str)
        (let loop 
            ((chars (string->list str))
                (word '())
                (words '())
            )
            (cond
                ((null? chars)
                    (if (null? word)
                        (reverse words)
                        (reverse (cons (list->string (reverse word)) words))
                    )
                )

                ((char=? (car chars) #\space)
                    (if (null? word)
                        (loop (cdr chars) '() words)
                        (loop (cdr chars) '()
                                (cons (list->string (reverse word)) words)
                        )
                    )
                )

                (else
                    (loop (cdr chars) (cons (car chars) word) words)
                )
            )
        )
    )

    ;; ============
    ;; Check Args
    ;; ============
    (define (validate-args _action _extra)
        (let ((len (length _extra)))
            (cond
                ((= len 0)
                    (if (member _action '("count" "print" "min" "max" "total" "avg")) #t #f)
                )

                ((= len 2)
                    (if (and (member _action '("count" "print" "min" "max" "total" "avg"))
                        (member (car _extra) '("eq" "ne" "gt" "ge" "lt" "le"))) #t #f)
                )
                (else #f)
            )    
        )
    )

    ;; ============
    ;; Process Args
    ;; ============
    (define (process file action extra)
        (let ((in (open-input-file file))
            (emps '()))
        
            ;; Read loop
            (let loop ((line (read-line in)))
                (if (not (eof-object? line))
                    (begin
                        (if (> (string-length line) 0) (set! emps (cons line emps)))
                        (loop (read-line in)))
                    (close-input-port in)
                )
            )

            ;; Internal Salary Function
            (define (salary line)
                (let ((p (split-string line)))
                    (cond
                        ((string=? (car p) "salaried") 
                            (string->number (list-ref p 3))
                        )
                        ((string=? (car p) "hourly") 
                            (let ((hrs (string->number (list-ref p 3))) 
                                (rate (string->number (list-ref p 4))))
                                
                                (cond
                                    ;; <= 40 hours
                                    ((<= hrs 40)
                                        (* hrs rate))

                                    ;; 40–50 hours
                                    ((<= hrs 50)
                                        (+ (* 40 rate)
                                        (* (- hrs 40) rate 1.5)))

                                    ;; > 50 hours
                                    (else
                                        (+ (* 40 rate)
                                        (* 10 rate 1.5)
                                        (* (- hrs 50) rate 2.0)))
                                )
                            )
                        )
                    
                        ((string=? (car p) "commission") 
                            (let ((min-pay (string->number (list-ref p 3)))
                                    (sales (string->number (list-ref p 4)))
                                    (rate (string->number (list-ref p 5))))
                                (max min-pay (* sales rate))
                            )
                        )
                        (else 0)
                    )
                )
            )
        

            ;; Processing Body
            (let* 
                ((all-emps (reverse emps))
                    (op-str (if (null? extra) #f (car extra)))
                    (threshold (if (null? extra) #f (cadr extra)))
                    (op-func 
                        (cond 
                            ((equal? op-str "eq") =) 
                            ((equal? op-str "ne") (lambda (a b) (not (= a b))))
                            ((equal? op-str "gt") >) ((equal? op-str "ge") >=)
                            ((equal? op-str "lt") <) ((equal? op-str "le") <=)
                            (else (lambda (a b) #t))
                        )
                    )
                    (filtered-emps (if (not op-str) all-emps
                        (filter (lambda (e) (op-func (salary e) threshold)) all-emps))
                    )
                )
            
            
                (cond
                    ((string=? action "count")
                        (display "There are ") (display (length filtered-emps)) (display " employees\n")
                    )

                    ((string=? action "total")
                        (display "Total payment is $")
                        (display (apply + (map salary filtered-emps))) (newline)
                    )

                    ((string=? action "avg")
                        (display "Average payment per employee is $")
                        (if (null? filtered-emps) (display "0")
                            (display (/ (apply + (map salary filtered-emps)) (length filtered-emps))))
                        (newline)
                    )

                    ((string=? action "print")
                        (for-each (lambda (line)
                            (let* ((p (split-string line))
                                (type (car p))
                                (name (string-append (list-ref p 1) " " (list-ref p 2)))
                                (earned (salary line)))
                            (cond 
                                ((string=? type "salaried")
                                (display "Salaried employee: ") (display name) (display ",")  (newline) 
                                (display "weekly salary: ") (display (list-ref p 3)) (newline))
                                
                                ((string=? type "hourly")
                                (display "Hourly employee: ") (display name) (newline)
                                (display "hours worked: ") (display (list-ref p 3)) (display ",") 
                                (display "hourly rate: ") (display (list-ref p 4)) (newline))
                                
                                ((string=? type "commission")
                                (display "Commission employee: ") (display name)  (newline)
                                (display "minimum salary: ") (display (list-ref p 3)) (display ",") 
                                (display " sales amount: ") (display (list-ref p 4))  (display ",") 
                                (display " commission rate: ") 
                                (display (* 100 (string->number (list-ref p 5)))) (display "%")  (newline)))
                            
                            (display "earned $") (display earned) (newline) (newline)))
                        filtered-emps)
                    )

                    ((string=? action "min")
                        (if (not (null? filtered-emps))
                            (let ((min-line (car filtered-emps)))
                            
                            (for-each
                                (lambda (line)
                                (if (< (salary line) (salary min-line))
                                    (set! min-line line)))
                                filtered-emps)
                            
                            (for-each (lambda (line)
                                (let* ((p (split-string line))
                                        (type (car p))
                                        (name (string-append (list-ref p 1) " " (list-ref p 2)))
                                        (earned (salary line)))
                                
                                (cond 
                                    ((string=? type "salaried")
                                    (display "Salaried employee: ") (display name) (newline)
                                    (display "weekly salary: ") (display (list-ref p 3)) (newline))
                                    
                                    ((string=? type "hourly")
                                    (display "Hourly employee: ") (display name) (newline)
                                    (display "hours worked: ") (display (list-ref p 3)) (display ",")
                                    (display " hourly rate: ") (display (list-ref p 4)) (newline))
                                    
                                    ((string=? type "commission")
                                    (display "Commission employee: ") (display name)  (newline)
                                    (display "minimum salary: ") (display (list-ref p 3)) (display ",") 
                                    (display " sales amount: ") (display (list-ref p 4))  (display ",") 
                                    (display " commission rate: ") 
                                    (display (* 100 (string->number (list-ref p 5)))) (display "00%")))
                                
                                (display "earned $") (display earned)))
                                (list min-line))))
                        (newline)
                    )

                    ((string=? action "max")
                        (if (not (null? filtered-emps))
                            (let ((max-line (car filtered-emps)))
                            
                            ;; find max employee
                            (for-each
                                (lambda (line)
                                (if (> (salary line) (salary max-line))
                                    (set! max-line line)))
                                filtered-emps)
                            
                            ;; print that employee
                            (for-each (lambda (line)
                                (let* ((p (split-string line))
                                        (type (car p))
                                        (name (string-append (list-ref p 1) " " (list-ref p 2)))
                                        (earned (salary line)))
                                
                                (cond 
                                    ((string=? type "salaried")
                                    (display "Salaried employee: ") (display name) (newline)
                                    (display "weekly salary: ") (display (list-ref p 3)) (newline))
                                    
                                    ((string=? type "hourly")
                                    (display "Hourly employee: ") (display name) (newline)
                                    (display "hours worked: ") (display (list-ref p 3)) (display ",")
                                    (display " hourly rate: ") (display (list-ref p 4)) (newline))
                                    
                                    ((string=? type "commission")
                                    (display "Commission employee: ") (display name) (newline)
                                    (display "minimum salary: ") (display (list-ref p 3)) (display ",") 
                                    (display " sales amount: ") (display (list-ref p 4))  (display ",") 
                                    (display " commission rate: ") 
                                    (display (* 100 (string->number (list-ref p 5)))) (display "00%")))
                                
                                (display "earned $") (display earned) (newline)))
                                (list max-line))))
                    )
                )
            )
        )
    )

    ;; ============
    ;; Args Filter
    ;; ============
    (let ((num-args (length args)))
        (cond
            ((not (or (= num-args 2) (= num-args 4)))
                (display "Usage: (perform employee_file action)\n")
                (display "or\n")
                (display "(perform employee_file action operator threshold)\n\n")
                (display "Valid actions: count print min max total avg\n")
                (display "Valid operators: eq ne gt ge lt le\n")
            )
            (else
                (let ((file (car args))
                    (action (cadr args))
                    (extra (cddr args)))
                    (display "\n")
                (process file action extra))
            )
        )
    )
)