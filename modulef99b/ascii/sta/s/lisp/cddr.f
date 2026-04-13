      integer function cddr(l)
      integer l
      include 'cmmlistes.ins'
      cddr= cdr(cdr(l))
      end
