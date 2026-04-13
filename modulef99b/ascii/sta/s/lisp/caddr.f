      integer function caddr(l)
      integer l
      include 'cmmlistes.ins'
      caddr= car(cdr(cdr(l)))
      end
