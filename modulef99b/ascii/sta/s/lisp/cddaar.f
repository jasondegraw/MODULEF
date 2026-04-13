      integer function cddaar(l)
      integer l
      include 'cmmlistes.ins'
      cddaar= cdr(cdr(car(car(l))))
      end
