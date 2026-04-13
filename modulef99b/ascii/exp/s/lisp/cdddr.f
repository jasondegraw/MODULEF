      integer function cdddr(l)
      integer l
      include 'cmmlistes.ins'
      cdddr= cdr(cdr(cdr(l)))
      end
