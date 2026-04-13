      subroutine colbut(ptbut,colfnd,coltxt)
      integer ptbut,colfnd,coltxt
c    en in:
c       ptbut pointeur sur un bouton
c    en out:
c       colfnd = numero de couleur du fond du bouton   
c       coltxt = numero de couleur du text du bouton   
       include 'boutons.ins'
C ======================================================================
      integer nbcol
           
      if(ptbut.le.0)return
      call inbcol(nbcol)
      if(nbcol.eq.2)then  ! cas du noir et blanc 
        if(onoff(ptbut))then 
          colfnd=1   ! fond on
          coltxt=0   ! text on 
        else
          colfnd=0   ! fond off
          coltxt=1   ! text off 
        endif
      else
        if(onoff(ptbut))then 
          colfnd=tcbut(3,butcol(ptbut))   ! fond on
          coltxt=tcbut(4,butcol(ptbut))   ! text on 
        else
          colfnd=tcbut(1,butcol(ptbut))   ! fond off
          coltxt=tcbut(2,butcol(ptbut))   ! text off 
        endif
      endif
      end
