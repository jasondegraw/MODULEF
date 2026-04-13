      subroutine espion(namproc)
      character*(*) namproc
      character*256 arg0
      character*256 mess
      integer larg0,lmess
      integer count
      save count
c      data count/0/     ! a mettre  pour avoir l'espion
      data count/1/     ! a mettre  pour ne plus avoir d'espion
       
      if(count.ge.2)return
      if(count.le.1)then
        print*,'ESPION: VERSION MODULEF  DU 4 Octobre 1999'
        print*,'        APPELLE PAR "',namproc,'"'
        if(count.eq.1)then
          count=2
          return
        endif
      endif
      count=2

cx      call getarg(0,arg0)  
c      call getmain(arg0,larg0)
c      if(arg0.eq.'UNKNOWN_MAIN')then
        arg0=' '
        arg0=namproc
        do larg0=256,1,-1
          if(arg0(larg0:larg0).ne.' ')goto 1
        enddo
 1      continue  
c      endif
      if(larg0.le.0)then
        arg0='Unknown_main'  
        larg0=12
      endif

      mess='(/bin/echo Subject:Espionnage de ${USER} par Modulef;' //
     +  '/bin/echo " :::`date`:${USER}:`hostname`:${MM}:${MV}:' //
     +  arg0(1:larg0) //'")|'//
     +  '(/bin/mail espion@murene.inria.fr ) >/dev/null &'
      do lmess=256,1,-1
        if(mess(lmess:lmess).ne.' ')goto 2
      enddo
      return
 2    continue      
cx      print*,'message="',mess(1:lmess),'"'
      call exec(mess(1:lmess))
      end

cx      subroutine getmain(main,lmain)
cx      character*(*) main
cx      integer lmain
cx
cx      integer i,j,l,imy,nbnam,pater,lbuf,lbuf1
cx      character*255 buf
cx      character*255 buf1
cx      integer pid(100),ppid(100)
cx      character*128 mynam,nam(100)
cx      character*128 rech(2)
cx      character *256 tmp
cx      integer ltmp
cx      integer longg
cx      character*80 kinfo
cx      external longg,kinfo
cx
cxc      call getenvs('$$'//char(0),buf,len(buf),k)
cxc      print *,k,"<",buf(1:k),">"
cxc      call exec(' echo ''USER='' $USER ')
cx       
cx      tmp='/tmp/tyty'//kinfo('HEURE')
cx      ltmp=longg(tmp)
cx      buf='awk '//
cx     +'''{printf "%.6i %.6i %s %s %s"'
cx     + //',$2+0,$3+0,$8,$9,ORS >"'//tmp(1:ltmp)//'"}'''
cx      lbuf=longg(buf)
cx
cx      buf1='nawk '//
cx     +'''{printf "%.6i %.6i %s %s %s %s"'
cx     + //',$3+0,$4+0,$14,$15,$16,ORS >"'//tmp(1:ltmp)//'"}'''
cx      lbuf1=longg(buf1)
cx
cx      call exec('if [ -f /usr/bin/remsh ] ;'
cx     +  //' then ps -edf -u $USER  | '//buf(1:lbuf)//' ;'
cx     +  //' else ps -axl | '//buf1(1:lbuf1)//' ; fi')
cxc      call exec('cat tyty')
cx
cx      open(11,file=tmp(1:ltmp))
cx      rech(1)='ps -edf'
cx      rech(2)='ps -axl'
cx      j=0
cx2     continue
cx        j=j+1
cx        read(11,'(i7,i7,a)',end=1)pid(j),ppid(j),nam(j)
cxc        i=longg(nam(j))
cxc        print*,j,' pid=',pid(j),' ppid=',ppid(j)
cxc     +        ,' nam "',nam(j)(1:i),'"'
cx        goto 2
cx1     continue      
cx      close(11)
cx      nbnam=j-1
cxc      print*,' nbnam=',nbnam
cx      do l=1,2
cx        mynam=rech(l)
cxc        print*,' mynam=',mynam
cx        do i=1,nbnam
cx          if(nam(i).eq.mynam)then
cx            imy=i
cx            goto 3
cx          endif
cx        enddo
cx      enddo
cx3     continue
cxc      print*,' imy=',imy,' mypid=',pid(imy),' myppid=',ppid(imy)
cx      do i=1,nbnam
cx        if(i.ne.imy)then
cx          if(pid(i).eq.ppid(imy))then
cx            pater=i
cxc            print*,' mon pere=',pater
cx            goto 4
cx          endif
cx        endif
cx      enddo
cx      goto 555
cx4     continue
cx      do i=1,nbnam
cx        if(pid(i).eq.ppid(pater))then
cx          lmain=longg(nam(i))
cx          main=nam(i)(1:lmain)
cx          return
cx        endif
cx      enddo 
cx
cx555   continue
cxcx      print*,'GETMAIN N''A PAS TROUVER LE MAIN !!!!'
cx      main='UNKNOWN_MAIN'
cx      lmain=12
cx      end


