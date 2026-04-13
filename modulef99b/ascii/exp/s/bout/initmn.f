      subroutine initmn
c     initialisation menus
       include 'menus.ins'
c===============================================================
      integer i

      nbmenu=0
      nnbut=0
      nbfen=0
      do i=1,maxmen
        adrfen(i)=0
        adrmen(i)=0
        stkmen(i)=0
        lnkmen(i)=0
      enddo
      call inibut    ! init pour les boutons 
      end
