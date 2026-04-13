      integer function cddar(l)
      integer l
      include 'cmmlistes.ins'
      cddar= cdr(cdr(car(l)))
      end
