      integer function cdaar(l)
      integer l
      include 'cmmlistes.ins'
      cdaar= cdr(car(car(l)))
      end
