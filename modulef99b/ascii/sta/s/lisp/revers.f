c     f_lisp
      function revers(pt1)
      integer pt1
c
c     renvoie revers= pointeur sur la liste inversee
c     elle ne modifie pas la liste pt1
c
      include 'cmmlistes.ins'
c
      integer pt,revers,cons
      external cons
 
      pt=pt1
      revers=nil
1     continue
      if(pt.ne.nil)then
        revers=cons(car(pt),revers)
        pt=cdr(pt)
        goto 1
      endif
      end
