      integer function pticod(icod)
      integer icod
c     renvoie le pointeur sur le bouton de icode icod
c     en in:
c       cod = code entier du bouton
c     en out:
c       pticod = pointeur sur le bouton de code entier 'icod'
       include 'boutons.ins'
C ======================================================================
      integer i

      do  i=1,nbbut
        if(typbut(i).gt.0)then
          if(icode(i).eq.icod)then
            pticod=i
            return
          endif
        endif
      enddo
      pticod=0   ! pas trouve 
      end
