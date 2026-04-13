      integer function cddddr(l)
      integer l
      include 'cmmlistes.ins'
      cddddr= cdr(cdr(cdr(cdr(l))))
      end
