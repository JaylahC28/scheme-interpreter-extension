; returns the numerator of a number
(define (numerator x)
  (if (integer? x)
      x
      (cadr x)))

; returns the denominator of a number
(define (denominator x)
  (if (integer? x)
      1
      (caddr x)))

; returns the absolute value of a number
(define (abs x)
  (if (integer? x)
      (if (b< x 0) (b- 0 x) x)
      (simplify
        (abs (numerator x))
        (abs (denominator x)))))

; saves the original integer-only number predicate
(define original-number? number?)

; checks if a value is an integer
(define (integer? x)
  (original-number? x))

; checks if a value is a rational number
(define (rational? x)
  (cond
    ((integer? x) #t)
    ((not (pair? x)) #f)
    ((not (eq? (car x) 'rational)) #f)
    ((not (pair? (cdr x))) #f)
    ((not (pair? (cddr x))) #f)
    ((not (null? (cdddr x))) #f)
    ((not (integer? (cadr x))) #f)
    ((not (integer? (caddr x))) #f)
    (else (not (b= (caddr x) 0)))))

; checks if a value is a number
(define (number? x)
  (rational? x))

; calculates integer division using repeated subtraction
(define (quotient-positive x y)
  (if (b< x y)
      0
      (b+ 1 (quotient-positive (b- x y) y))))

; returns the integer quotient
(define (quotient x y)
  (cond
    ((b= y 0) "Error: division by zero")
    ((b< x 0)
     (if (b< y 0)
         (quotient-positive (abs x) (abs y))
         (b- 0 (quotient-positive (abs x) y))))
    ((b< y 0)
     (b- 0 (quotient-positive x (abs y))))
    (else (quotient-positive x y))))

; returns the remainder after integer division
(define (remainder x y)
  (b- x (b* y (quotient x y))))

; finds the greatest common divisor using euclid's algorithm
(define (gcd-two x y)
  (if (b= y 0)
      (abs x)
      (gcd-two y (remainder x y))))

(define (gcd . l)
  (if (null? l)
      0
      (gcd-two (car l) (apply gcd (cdr l)))))

; finds the least common multiple
(define (lcm-two x y)
  (if (or (b= x 0) (b= y 0))
      0
      (quotient (abs (b* x y)) (gcd-two x y))))

(define (lcm . l)
  (if (null? l)
      1
      (lcm-two (car l) (apply lcm (cdr l)))))

; simplifies a rational number
(define (simplify n d)
  (if (b= d 0)
      "Error: division by zero"
      (let ((g (gcd n d)))
        (let ((num (quotient n g))
              (den (quotient d g)))
          (if (b< den 0)
              (simplify (b- 0 num) (b- 0 den))
              (if (b= den 1)
                  num
                  (list 'rational num den)))))))

; checks if two values are equivalent
(define (eqv? x y)
  (if (and (number? x) (number? y))
      (= x y)
      (eq? x y)))

; compares values and nested lists
(define (equal? x y)
  (cond
    ((and (number? x) (number? y))
     (= x y))
    ((or (number? x) (number? y)) #f)
    ((and (pair? x) (pair? y))
     (and (equal? (car x) (car y))
          (equal? (cdr x) (cdr y))))
    ((and (string? x) (string? y))
     (string=? x y))
    (else (eqv? x y))))

(define (b> x y) (b< y x))
(define (b<= x y) (or (b= x y) (b< x y)))
(define (b>= x y) (or (b= x y) (b> x y)))

; compares two numbers for equality
(define (equal-number? x y)
  (b= (b* (numerator x) (denominator y))
      (b* (numerator y) (denominator x))))

; compares two numbers using cross multiplication
(define (less-number? x y)
  (let ((a (b* (numerator x) (denominator y)))
        (b (b* (numerator y) (denominator x))))
    (if (b< (b* (denominator x) (denominator y)) 0)
        (b< b a)
        (b< a b))))

; checks if all arguments are equal
(define (= x y . l)
  (if (null? l)
      (equal-number? x y)
      (and (equal-number? x y)
           (apply = (cons y l)))))

; checks if arguments are increasing
(define (< x y . l)
  (if (null? l)
      (less-number? x y)
      (and (less-number? x y)
           (apply < (cons y l)))))

; checks if arguments are decreasing
(define (> x y . l)
  (if (null? l)
      (less-number? y x)
      (and (less-number? y x)
           (apply > (cons y l)))))

; checks if arguments are increasing or equal
(define (<= x y . l)
  (if (null? l)
      (not (less-number? y x))
      (and (not (less-number? y x))
           (apply <= (cons y l)))))

; checks if arguments are decreasing or equal
(define (>= x y . l)
  (if (null? l)
      (not (less-number? x y))
      (and (not (less-number? x y))
           (apply >= (cons y l)))))

; checks the sign of a number
(define (zero? x) (= x 0))
(define (positive? x) (> x 0))
(define (negative? x) (< x 0))

; finds the largest number
(define (max-rest x l)
  (if (null? l)
      x
      (if (> (car l) x)
          (max-rest (car l) (cdr l))
          (max-rest x (cdr l)))))

(define (max x . l)
  (max-rest x l))

; finds the smallest number
(define (min-rest x l)
  (if (null? l)
      x
      (if (< (car l) x)
          (min-rest (car l) (cdr l))
          (min-rest x (cdr l)))))

(define (min x . l)
  (min-rest x l))

; adds two numbers
(define (add-two x y)
  (simplify
    (b+ (b* (numerator x) (denominator y))
        (b* (numerator y) (denominator x)))
    (b* (denominator x) (denominator y))))

(define (+ . l)
  (if (null? l)
      0
      (add-two (car l) (apply + (cdr l)))))

; subtracts two numbers
(define (subtract-two x y)
  (simplify
    (b- (b* (numerator x) (denominator y))
        (b* (numerator y) (denominator x)))
    (b* (denominator x) (denominator y))))

; subtracts arguments from left to right
(define (subtract-rest x l)
  (if (null? l)
      x
      (subtract-rest
        (subtract-two x (car l))
        (cdr l))))

(define (- x . l)
  (if (null? l)
      (subtract-two 0 x)
      (subtract-rest x l)))

; multiplies two numbers
(define (multiply-two x y)
  (simplify
    (b* (numerator x) (numerator y))
    (b* (denominator x) (denominator y))))

(define (* . l)
  (if (null? l)
      1
      (multiply-two (car l)
                    (apply * (cdr l)))))

(define (not b) (if b #f #t))
(define (and x y) (if x y #f))
(define (or x y) (if x #t y))

(define (caar x) (car (car x)))
(define (cadr x) (car (cdr x)))
(define (cdar x) (cdr (car x)))
(define (cddr x) (cdr (cdr x)))
(define (caaar x) (car (car (car x))))
(define (caadr x) (car (car (cdr x))))
(define (cadar x) (car (cdr (car x))))
(define (caddr x) (car (cdr (cdr x))))
(define (cdaar x) (cdr (car (car x))))
(define (cdadr x) (cdr (car (cdr x))))
(define (cddar x) (cdr (cdr (car x))))
(define (cdddr x) (cdr (cdr (cdr x))))
(define (caaaar x) (car (car (car (car x)))))
(define (caaadr x) (car (car (car (cdr x)))))
(define (caadar x) (car (car (cdr (car x)))))
(define (caaddr x) (car (car (cdr (cdr x)))))
(define (cadaar x) (car (cdr (car (car x)))))
(define (cadadr x) (car (cdr (car (cdr x)))))
(define (caddar x) (car (cdr (cdr (car x)))))
(define (cadddr x) (car (cdr (cdr (cdr x)))))
(define (cdaaar x) (cdr (car (car (car x)))))
(define (cdaadr x) (cdr (car (car (cdr x)))))
(define (cdadar x) (cdr (car (cdr (car x)))))
(define (cdaddr x) (cdr (car (cdr (cdr x)))))
(define (cddaar x) (cdr (cdr (car (car x)))))
(define (cddadr x) (cdr (cdr (car (cdr x)))))
(define (cdddar x) (cdr (cdr (cdr (car x)))))
(define (cddddr x) (cdr (cdr (cdr (cdr x)))))

(define (list . l) l)

(define (length l)
  (if (null? l) 0
      (b+ 1 (length (cdr l)))))

; searches an association list using eq?
(define (assq x l)
  (cond
    ((null? l) #f)
    ((eq? x (caar l)) (car l))
    (else (assq x (cdr l)))))

; searches an association list using eqv?
(define (assv x l)
  (cond
    ((null? l) #f)
    ((eqv? x (caar l)) (car l))
    (else (assv x (cdr l)))))

; searches an association list using equal?
(define (assoc x l)
  (cond
    ((null? l) #f)
    ((equal? x (caar l)) (car l))
    (else (assoc x (cdr l)))))

; n-ary map not yet implemented
(define (map f l)
  (if (null? l) '()
      (cons (f (car l)) (map f (cdr l)))))

; n-ary for-each not yet implemented
(define (for-each f l)
  (if (null? l) '()
      (begin (f (car l)) (for-each f (cdr l)))))

(define (eof-object? x)
  (eq? x 'end-of-file))

; divides two numbers
(define (divide-two x y)
  (simplify
    (b* (numerator x) (denominator y))
    (b* (denominator x) (numerator y))))

; divides remaining arguments from left to right
(define (divide-rest x l)
  (if (null? l)
      x
      (divide-rest (divide-two x (car l))
                   (cdr l))))

; supports one or more arguments
(define (/ x . l)
  (if (null? l)
      (divide-two 1 x)
      (divide-rest x l)))

; prints the remaining elements of a list
(define (w-list l)
  (cond
    ((null? l)
     (display ")"))
    ((and (pair? l) (not (rational? l)))
     (display " ")
     (w (car l))
     (w-list (cdr l)))
    (else
     (display " . ")
     (w l)
     (display ")"))))

; prints numbers and lists on one line
(define (w x)
  (cond
    ((integer? x)
     (write x))
    ((rational? x)
     (let ((r (simplify (numerator x)
                        (denominator x))))
       (if (integer? r)
           (write r)
           (begin
             (write (numerator r))
             (display "/")
             (write (denominator r))))))
    ((pair? x)
     (display "(")
     (w (car x))
     (w-list (cdr x)))
    (else
     (write x))))