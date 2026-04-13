c     f_lisp
      function removv(s,l)
      integer s,l
c
c    renvoie une liste qui est la liste l moins la liste s
c     on teste si il existe une cellule de l tel que son car = s
c     elle ne modifie pas la liste l ni s
c
      include 'cmmlistes.ins'
c
      integer pt,der,removv,cons
      external cons
 
      removv=nil
      if(l.ne.nil)then
        pt=l
1       continue
        if(pt.ne.nil)then
          if(car(pt).ne.s)then
            if(removv.eq.nil)then
              removv=cons(car(pt),nil)
              der=removv
            else
              cdr(der)=cons(car(pt),nil)
              der=cdr(der)
            endif
          endif
          pt=cdr(pt)
          goto 1
        endif
      endif
      end
