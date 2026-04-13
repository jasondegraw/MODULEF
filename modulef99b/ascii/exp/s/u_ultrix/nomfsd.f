      character*80 function nomfsd(nomger,nomsd)
      character*(*) nomsd,nomger,nom*256
      integer i
      if(nomger.eq.' ') then
        nom = 'SD_MODULEF.'//nomsd
      else
        nom = nomger//'.'//nomsd
      endif
      i=0
      nomfsd=' '
      do 10 j=1,256
       if(nom(j:j).ne.' ') then
        i=i+1
        nomfsd(i:i)=nom(j:j)
        if(i.ge.80) return
       endif
10    continue
      end   
