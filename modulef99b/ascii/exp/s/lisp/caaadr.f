      integer function caaadr(l)
      integer l
      include 'cmmlistes.ins'
      caaadr= car(car(car(cdr(l))))
      end
