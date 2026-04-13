      integer function cdaddr(l)
      integer l
      include 'cmmlistes.ins'
      cdaddr= cdr(car(cdr(cdr(l))))
      end
