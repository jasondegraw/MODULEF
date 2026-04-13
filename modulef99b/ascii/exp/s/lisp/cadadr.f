      integer function cadadr(l)
      integer l
      include 'cmmlistes.ins'
      cadadr= car(cdr(car(cdr(l))))
      end
