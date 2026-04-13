      integer function cadddr(l)
      integer l
      include 'cmmlistes.ins'
      cadddr= car(cdr(cdr(cdr(l))))
      end
