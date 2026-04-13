      subroutine dowtxt(ptbut)
      integer ptbut
c     descend la fenetre de regard de une ligne (down)
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
C ======================================================================
      integer i
        

      i=bastxt(ptbut)
      if(i.eq.pretxt(ptbut))then
        return
      endif
      if(i-1.lt.pttxt(ptbut))then
        i=pttxt(ptbut)+memtxt(ptbut)-1
      else
        i=i-1
      endif
      bastxt(ptbut)=i
      end 
