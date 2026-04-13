      integer function caddar(l)
      integer l
      include 'cmmlistes.ins'
      caddar= car(cdr(cdr(car(l))))
      end
