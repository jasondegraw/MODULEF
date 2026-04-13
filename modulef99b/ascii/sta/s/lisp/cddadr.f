      integer function cddadr(l)
      integer l
      include 'cmmlistes.ins'
      cddadr= cdr(cdr(car(cdr(l))))
      end
