c     f_lisp
      function mapc(f,l)
      integer l
      external f
c
c     mapc applique la routine f sur touts les car(l)
c     mapc retourne nil
c
      include 'cmmlistes.ins'
      integer mapc
c
      mapc=l
1     continue
      if(mapc.ne.nil)then
        call f(car(mapc))
        mapc=cdr(mapc)
        goto 1
      endif
      end
