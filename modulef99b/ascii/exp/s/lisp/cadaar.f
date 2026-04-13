      integer function cadaar(l)
      integer l
      include 'cmmlistes.ins'
      cadaar= car(cdr(car(car(l))))
      end
