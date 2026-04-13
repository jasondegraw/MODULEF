      subroutine uptxt(ptbut)
      integer ptbut
c     monte la fenetre de regard de une ligne    (up)
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
C ======================================================================
      integer i,j
        
      j=bastxt(ptbut)  ! ligne du bas 
      do i=1,nbline(ptbut)
        if(j+1.gt.pttxt(ptbut)+memtxt(ptbut)-1)then
          j=pttxt(ptbut)
        else
          j=j+1
        endif
      enddo
      if(j.eq.pretxt(ptbut))then
        return
      endif

      i=bastxt(ptbut)
      if(i+1.gt.pttxt(ptbut)+memtxt(ptbut)-1)then
        i=pttxt(ptbut)
      elseif(llnum(i+1).ge.nbline(ptbut))then
        i=i+1
      endif
      bastxt(ptbut)=i
      end 
