      integer function caadar(l)
      integer l
      include 'cmmlistes.ins'
      caadar= car(car(cdr(car(l))))
      end
