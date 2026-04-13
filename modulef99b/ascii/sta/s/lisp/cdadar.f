      integer function cdadar(l)
      integer l
      include 'cmmlistes.ins'
      cdadar= cdr(car(cdr(car(l))))
      end
