 
c     f_lisp
      function member(s,l)
      integer s,l
c
c     renvoie une liste qui est la partie de l commencant par s ou nil
c     on teste si il existe une cellule de l tel que son car = s
c     elle ne modifie pas la liste l ni s
c
      include 'cmmlistes.ins'
c
      integer pt,member,cons
      external cons
 
      member=nil
      if(l.ne.nil)then
        pt=l
1       continue
        if(pt.ne.nil)then
          if(car(pt).eq.s)then
            member=cons(car(pt),cdr(pt))
            return
          endif
          pt=cdr(pt)
          goto 1
        endif
      endif
      end
