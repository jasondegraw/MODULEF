      subroutine demkmn (numn)
c---------------------------------------------------------------
c  but : unmark  toutes les cases du menu numn
c---------------------------------------------------------------
      integer numn,i
      include 'emc2_commons.ins'
      do 10 i=1,tmxm
       mkcase(i,numn)=unmark
10    continue
      end
