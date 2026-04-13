      integer function caadr(l)
      integer l
      include 'cmmlistes.ins'
      caadr= car(car(cdr(l)))
      end
