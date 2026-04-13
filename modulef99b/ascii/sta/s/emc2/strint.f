      subroutine strint(i,string,l)
c---------------------------------------------------------------------
c     but transformer l'entier i en chaine string est l est longueur
c--------------------------------------------------------------------
      character*(*) string,str*10
      integer i,l,j
      write (str,'(I10)') i
      j=1
1     if(str(j:j).eq.' ') then
       j=j+1
       if(j.lt.10) goto 1
      endif
      string = str(j:)
      l = min(len(string),11-j)
      end
