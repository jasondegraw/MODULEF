c     f_lisp
      function length(pt)
      integer pt
c
c     length=nombre d'elements de la liste pt
c
      include 'cmmlistes.ins'
c
      integer pt1,length
 
      pt1=pt
      length=0
1     continue
      if(pt1.ne.nil)then
        length=length+1
        pt1=cdr(pt1)
        goto 1
      endif
      end
