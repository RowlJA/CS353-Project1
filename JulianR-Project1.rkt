#lang racket

(define (isFile? x) ;Identifier function for files formated as: name #weight
  (cond
    [(and (list? x) (= (length x) 2) (number? (second x))) #t]

    [else #f]))

(define (name? x) (or (string? x) (symbol? x))) ;Identifier function for names


(define (starts-with-@? s) ;Identifier function for compression symbol
  (and (string? s) (> (string-length s) 0) (char=? (string-ref s 0) #\@)))


(define (count-files x)
  (cond
    ; Base case 1: x is a file (list with name and size)
    [(isFile? x) 1]
    
    ; Base case 2: x is just a symbol or number (not a file/directory)
    [(not (list? x)) 0]
    
    ; Recursive case: x is a list (directory or list of items)
    [else
     ; Process each element in the list recursively
     (foldl + 0 (map count-files x))]))

(define (find-file filename x)
  (foldl (λ (item found)
           ;Base case: File is present
           (if found #t
               
               (cond
                 ;File Found
                 [(and (isFile? item)(eq? (first item) filename)) #t]
                 ;File not found continue checking recusively
                 [(and (list? item) (symbol? (first item)) (list? (rest item)))
                  (find-file filename (rest item))]
                 ;File not found no remaining list to check
                 [else #f])))              
         #f x))


(define (total-cost disk-map)
  (define (helper x depth is-compressed?)
    (match x
      ; File case: add depth to size
      [(? isFile?)(+ (if is-compressed? (/(second x)2)(second x)) depth)]
      
      ; Empty/non-list case
      [(? (compose not list?)) 0]
      
      ; Folder case
      [(cons (? name?) contents)
       
       ; Calculate new compression state for contents
       (let* ([folder-str (if (symbol? (car x))
                            (symbol->string (car x))
                            (car x))]
              
              [new-compressed? (if (starts-with-@? folder-str)
                                   (not is-compressed?) is-compressed?)])
         
         ; Calculate sum of all items in this folder
         ; Items in this folder are at depth+1
         (foldl + 0 (map (λ (item)
                         (helper item (+ depth 10) new-compressed?)) contents)))]
      
      ; Catch-all pattern
      [_ 0]))
  
  (helper disk-map -10 #f))
      


(define (list-heavy-files max x)
  (define (helper x is-compressed?)
  (cond
    ;Split base case? for comparing file weight either compressed or not
    [(and(isFile? x)(eq? is-compressed? #t)) (if (> (/(second x)2) max) x
                   '())]
    [(and(isFile? x)(eq? is-compressed? #f)) (if (> (second x) max) x
                   '())]
    ;Catch case returns empty list
    [(not(list? x)) '()]
    ;Combination compression toggle and recusive file call
    [else
     (let* ([folder-str (if (symbol? (car x))
                            (symbol->string (car x))
                            (car x))]
            [new-compressed? (if (starts-with-@? folder-str)
                                   (not is-compressed?) is-compressed?)])
       (foldl append '() (map (λ (item) (helper item new-compressed?)) (cdr x))))]))
  (helper x #f))



(define (display-tree disk-map depth)
  (define (print-with-indent text level)
    (display (make-string (* 2 level) #\space))
    (display text)
    (newline))
  
  (cond
    ;; If it's a file
    [(isFile? disk-map)
     (print-with-indent (format "~a (~a)" (first disk-map) (second disk-map)) depth)]
    
    ;; If it's a folder (starts with a name and has contents)
    [(and (list? disk-map) (name? (first disk-map)))
     ;; Print folder name
     (print-with-indent (first disk-map) depth)
     ;; Process each item in the folder
     (for-each (lambda (item)
                 (display-tree item (+ depth 1)))
               (rest disk-map))]
    
    ;; Fallback for any other format (shouldn't occur with proper input)
    [else
     (print-with-indent "Unknown item format" depth)]))


(define (valid-disk? disk-map)
  (cond
    ;; Base case: empty list 
    [(null? disk-map) #t]
    
    ;; Check if it's a file
    [(isFile? disk-map) #t]
    
    ;; Check if it's a folder 
    [(and (list? disk-map) 
          (name? (first disk-map)))
     ;; Verify all items in the folder are valid
     (let check-items ([items (rest disk-map)])
       (cond
         [(null? items) #t]  ;; No more items to check
         [(valid-disk? (first items))  ;; Check current item recursively
          (check-items (rest items))]  
         [else #f]))]  
    
    [else #f]))



(define disk-small
  '(root
    (readme.txt 50)
    (images (logo.png 100))
    (src (main.rkt 200) (utils.rkt 150))))

(define disk-tiny
'(root (readme.txt 50)))

(define disk-deep
'(level0
  (level1
   (level2
    (deep-file.txt 100)))))

(define disk-compressed
'(root
  (@archive(file-a.zip 1000)
   (subfolder(file-b.txt 200)))))

(define disk-mixed
'(root
  (@private(secret.vault 100))
  (public(post.txt 100))))

(define disk-complex
'(root(system.sys 500)(@archive(photo.jpg 400)(@backups(notes.txt 600)(old-logs.zip 200)))(users(profile.png 100))))

(find-file 'notes.txt disk-complex)
(list-heavy-files 499 disk-compressed)
(display-tree disk-compressed 0)