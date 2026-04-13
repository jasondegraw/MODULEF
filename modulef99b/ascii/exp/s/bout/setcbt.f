      subroutine setcbt(ptbut,colfnd,coltxt)
      integer ptbut,colfnd,coltxt
c    en in:
c       ptbut pointeur sur un bouton
c       colfnd = numero de couleur du fond du bouton   
c       coltxt = numero de couleur du text du bouton   
       include 'boutons.ins'
C ======================================================================
      integer nbcol
           
      if(ptbut.le.0)return
      call inbcol(nbcol)
      if(nbcol.eq.2)then  ! cas du noir et blanc 
        if(onoff(ptbut))then 
          tcbut(3,butcol(ptbut))=1   ! fond on
          tcbut(4,butcol(ptbut))=0   ! text on 
        else
          tcbut(1,butcol(ptbut))=0   ! fond off
          tcbut(2,butcol(ptbut))=1   ! text off 
        endif
      else
        if(onoff(ptbut))then 
          tcbut(3,butcol(ptbut))=colfnd   ! fond on
          tcbut(4,butcol(ptbut))=coltxt   ! text on 
        else
          tcbut(1,butcol(ptbut))=colfnd   ! fond off
          tcbut(2,butcol(ptbut))=coltxt   ! text off 
        endif
      endif
      end
