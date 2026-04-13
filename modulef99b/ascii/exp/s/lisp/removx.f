c     f_lisp
      function removx(s,l)
      integer s,l
c
c    retire la liste s a la liste l et prend la valeur de l
c         si s n'est pas dans l : l est inchange
c     on teste si il existe une cellule de l tel que son car = s
c     elle ne modifie pas la liste s
c     elle modifie la liste l
c
      include 'cmmlistes.ins'
c
      integer pt,pt1,preced,removx
 
      if(l.ne.nil)then
        pt=l
        preced=nil
1       continue
        if(pt.ne.nil)then
          if(car(pt).eq.s)then
            if(preced.eq.nil)then
              l=cdr(pt)
            else
              cdr(preced)=cdr(pt)
            endif
            pt1=pt
            pt=cdr(pt)
            call back(pt1)
            goto 1
          endif
          preced=pt
          pt=cdr(pt)
          goto 1
        endif
      endif
      removx=l
      end
