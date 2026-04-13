      subroutine gibbsi (ch,n,nv,niveau,impre,nfout)
c+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      character*(*) ch
      integer n,nv(0:n+n),niveau,i,j,impre,nfout
      if(impre.le.-8) then
        write(nfout,*)
     +  '______________________________________________________________'
        write(nfout,*) ch
        write(nfout,*)' la stucture des niveaux est : '
        do 1 i=0,niveau
         write (nfout,*) 'niveau ',i,' sommet=',
     +                   (nv(j),j= nv(i)+1,nv(i+1))
1       continue
        write(nfout,*)
     +  '..............................................................'
      endif
      end
