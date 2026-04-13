 
c     f_lisp
      function mapc1(f,l)
      integer l
      external f
c
c     mapc1 est identique a mapc elle sert en cas de recursivitee
c     mapc1 applique la routine f sur touts les car(l)
c     mapc1 retourne nil
c
      include 'cmmlistes.ins'
      integer mapc1
c
      mapc1=l
1     continue
      if(mapc1.ne.nil)then
        call f(car(mapc1))
        mapc1=cdr(mapc1)
        goto 1
      endif
      end
