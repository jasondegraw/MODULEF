      integer function cadar(l)
      integer l
      include 'cmmlistes.ins'
      cadar= car(cdr(car(l)))
      end
