      character*(*) function scan99(i,txt)
c      scanner de mdfcol
      character*(*) txt
      integer i
c     en in:
c          i = position du caractere dans txt
c        txt = texte a scanner
c     en out:
c          i = position du caractere dans txt
c        txt = texte a scanner
c     scan99 = valeur du token detecte

c=====================================================================================                 
      integer l,j

      l=len(txt)
1     continue      
      if(i.lt.l)then
        if(txt(i:i).eq.' ')then
          i=i+1
          goto 1  ! mange les blancs de tete 
        else
          goto 10
        endif
      endif
      scan99=' '
      return
            
10    continue
      j=i ! premier caracter non blanc 
2     continue      
      i=i+1
      if(i.le.l)then
        if(txt(i:i).ne.' ')then
          goto 2
        endif
      endif
      i=i-1
      scan99=txt(j:i)
      i=i+1
      end
