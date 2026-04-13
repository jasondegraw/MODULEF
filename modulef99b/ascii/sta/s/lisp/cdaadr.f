      integer function cdaadr(l)
      integer l
      include 'cmmlistes.ins'
      cdaadr= cdr(car(car(cdr(l))))
      end
