      integer function cdaaar(l)
      integer l
      include 'cmmlistes.ins'
      cdaaar= cdr(car(car(car(l))))
      end
