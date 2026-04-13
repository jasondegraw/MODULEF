      subroutine refelm(j)
      integer j
c
c     elle affecte nureff au jeme element de bd
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i
 
      i=abs(j)
      call drawad(i,-1)
c      print*,'refelm:fissur: ',fissur,' j=',j
      if(fissur(i))then
        if(j.gt.0)then
          nuref(gauche,i)=nureff
        else
          nuref(droit,i)=nureff
        endif
      else
        nuref(gauche,i)=nureff
        nuref(droit,i)=nureff
      endif
      call drawad(i,0)
      return
      end
