      subroutine mshdwe (t)
c--------------------------------------------------------------
c  but : effacer et trace l'element t
c--------------------------------------------------------------
      integer t,s4(4),ra4(4),nse,i
      real xxx(4),yyy(4)
      external mshele
      integer mshele
      include 'emc2_commons.ins'
      nse = mshele (-t,s4,ra4)
      do 10 i=1,nse
       xxx(i)=cr(1,s4(i))
       yyy(i)=cr(2,s4(i))
10    continue
      call poly2f(xxx,yyy,nse,fond,pafond,2)
      end
