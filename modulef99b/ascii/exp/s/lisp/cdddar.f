      integer function cdddar(l)
      integer l
      include 'cmmlistes.ins'
      cdddar= cdr(cdr(cdr(car(l))))
      end
