        subroutine attach_vf (kunit,file_name,size,istat)
%nolist
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/ios.ins.ftn'
      include '/sys/ins/pfm.ins.ftn'
%list
      integer*4 taille_irec1
      parameter (taille_irec1=30)
      integer*2 ios_id,i_pad,size(2)
      integer*4 status
      integer*4 irec1(taille_irec1)
 
      common /phase2_ouput/ios_id,i_pad,irec1
c
      character*(*) file_name
 
      integer*4 kunit                !unit used for output
      integer*2 strlen
      integer*4 entete_len
      parameter (entete_len=len('VERSAPLOT9.2'))
      character*(entete_len) entete
      integer*4 uid_$nil(2)
      integer mode,istat
      data uid_$nil/0,0/
      data entete /'VERSAPLOT9.2'/
      data irec1 /0,2,3,301,4*0,3*1,0,2*200,264,1,6*0,-1,0,512,5*0/
c
c     calcul du nom du fichier
c
      mode = 2
c
c     ouverture du fichier
c
      open (unit=kunit,access='sequential',err=110,
     *        file=file_name,form='unformatted',iostat=istat,
     *        status='overwrite')
      if(istat.ne.0)return
      inquire(unit=kunit,strid=ios_id)
c
c     ecriture de l'entete versaplot9.2
c
      call ios_$put(ios_id,0,entete,entete_len,status)
      if(status.ne.status_$ok)call pfm_$error_trap(status)
c
c     ecriture du record donnant les informations sur le plotter
c
      irec1(6) = 2         ! mode raster 
      irec1(15)=(size(1)+7)/8     !nb d'octet par scan line 
      call ios_$put(ios_id,0,irec1,taille_irec1*4,status)
      if(status.ne.status_$ok)call pfm_$error_trap(status)
      return
c
c     cas d'erreur
c
110   continue
      open(unit=kunit,file='-errout',form='formatted')
      write(kunit,1000)file_name
1000  format(' attach: error in opening file :',a)
      call pfm_$error_trap(istat)
      return
      end
