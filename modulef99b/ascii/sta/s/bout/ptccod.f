      integer function ptccod(cod)
      character*(*) cod
c     renvoie le pointeur sur le bouton de code cod
c     en in:
c       cod = code caractere du bouton
c     en out:
c       ptccod = pointeur sur le bouton de code caractere 'cod'
       include 'boutons.ins'
C ======================================================================
      integer i

      do  i=1,nbbut
        if(typbut(i).gt.0)then
          if(code(i)(1:lcode(i)).eq.cod)then
            ptccod=i
            return
          endif
        endif
      enddo
      ptccod=0   ! pas trouve 
      end        
