      integer function caaddr(l)
      integer l
      include 'cmmlistes.ins'
      caaddr= car(car(cdr(cdr(l))))
      end
