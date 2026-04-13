c     f_lisp
      function last(pt1)
      integer pt1
c
c     last=pointeur sur le dernier cons de la la liste pt1
c
      include 'cmmlistes.ins'
      integer last
c
      last=pt1
      if(pt1.ne.nil)then
1       continue
        if(cdr(last).ne.nil)then
          last=cdr(last)
          goto 1
        endif
      endif
      end
