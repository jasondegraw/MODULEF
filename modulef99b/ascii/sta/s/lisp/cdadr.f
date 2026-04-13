      integer function cdadr(l)
      integer l
      include 'cmmlistes.ins'
      cdadr= cdr(car(cdr(l)))
      end
