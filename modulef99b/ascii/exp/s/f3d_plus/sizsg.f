      subroutine sizsg(nom,dimens,xmin,xmax,ymin,ymax,zmin,zmax)
c     retourne les extremums du segment nom et le nombre de dimentions
c        dans dimens (2 ou 3 )
      integer nom,dimens,etiq
c
c
c     nom fichier
      character*80 namfil
      character*80 buf
      real extrem(6),xmin,ymin,zmin,xmax,ymax,zmax
c
c
c     prefixe des fichiers
      namfil(1:8)='f3d_file'
      j=abs(nom)
      write(namfil(9:12),'(i3.3)')min(j,999)
      i=0
6789  continue
      i=i+1
      call getunf(etiq,namfil(1:11),namfil(12:16))
c
      open(etiq,file=namfil(1:11),form='formatted',status='readonly'
     +           ,iostat=io)
      if(io.ne.0) then
        if(i.lt.64)goto 6789
        return
      endif
1     continue
      read(etiq,'(a)',end=2)buf
      goto 1
2     continue
      read(buf,'(''c '',i1,6('','',g13.6))')
     +    dimens,extrem(1),extrem(2),extrem(3),extrem(4),extrem(5),
     +    extrem(6)
      xmin=extrem(1)
      xmax=extrem(2)
      ymin=extrem(3)
      ymax=extrem(4)
      if(dimens.eq.2)return
      zmin=extrem(5)
      zmax=extrem(6)
      end    
