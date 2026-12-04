(define (the-regs) 
  '(the-cars 
    the-cdrs 
    free 
    a 
    b 
    c ; normal registers
    p-1 
    p-2 
    p-val 
    p-cont 
    continue 
    temp
    temp-2
    null

    BH
    gc-buffer
    gc-temp
    gc-scan
    gc-root ; GC registers
    gc-cont
    new-cars
    new-cdrs
    gc-margin
  
    the-stack
    stack-cont ; Stack registers, mostly unused
    stack-io
    stack-depth
    max-stack-depth 

    exp
    env
    val
    program ; Lisp-2 registers
    proc 
    argl 
    unev
  
    global
    lib-1
    lib-2 ; Environment library registers
    lib-3
    lib-val)) 