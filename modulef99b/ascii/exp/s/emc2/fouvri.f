      integer function fouvri (unit,file,spec,recl)
      character*(*) file,spec
      character majusc*1,sp*256
      external majusc
      integer unit,recl,i

      do 10 i=1,len(spec)
        sp(i:i)=majusc(spec(i:i))
10    continue  
      call trunit (unit)
      call ouvrir (unit,file,sp(1:len(spec)),recl,fouvri)
      end
