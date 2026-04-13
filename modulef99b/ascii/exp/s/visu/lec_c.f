      subroutine lec_c(pto,nfic2,nbs,nbe,dim,dimm,nbc,nbl,nbp
     + ,typ,som,voi,flg,orig,nume,refe,reff
     + ,coord,refs,num,status)
      integer pto,nfic2,nbs,nbe,dimm,dim,nbc,nbl,nbp
      integer typ(nbe),som(4,nbe),voi(4,nbe),flg(nbe)
     +      ,orig(nbe),nume(nbe),refe(nbe)
     +      ,reff(2,nbe),refs(nbs),num(nbs)
      integer status
      real coord(dim,nbs)
c     dim dimension de l'objet,  dimm dimension lue sur le fichier
      include 'td2d.ins'
      include 'bds.ins'
c=====================================================================
      integer i,j,k,l,is   
      integer hcod,nhcod,arets,ns
      character*256 buf
      real vol,xmin,xmax
      external volume4
      real volume4

c     NON TRAITES:  ORIG

      status=0
      is=1
      print*,' on lit les ',nbs,' coord de dimension',dim
      print*,' nbc=',nbc,' nbl=',nbl,' nbp=',nbp,' nbs=',nbs
      read(nfic2,*,err=996,end=997)( (coord(k,i),k=1,dimm) , refs(i)
     +                             ,i=1,nbs)
      close(nfic2)
      goto 999
997   continue
      buf='       END OF FILE dans lecture des points'                  #FR
c     buf='       END OF FILE while reading points'                     #GB
      goto 10000
996   continue
      buf='        ERREUR dans lecture des points'                      #FR
c     buf='        ERROR while reading points'                          #GB
10000 continue
      if(is.eq.0)then
        close(nfic2)
      else
        is=0
        rewind(nfic2)
        read(nfic2,*)
        read(nfic2,*,err=996,end=997)(coord(dim,i), refs(i),i=1,nbc)
        if(nbl.eq.1.and.nbp.eq.1.and.dim.eq.2)then ! courbe
          do i=1,nbc
            coord(1,i)=i  ! en x on met l'indice
          enddo
          close(nfic2)
          goto 999
        elseif(nbl.gt.1.and.nbp.eq.1.and.dim.eq.3)then ! surface
          is=0
          do j=1,nbl
            do i=1,nbc
              is =is+1
              coord(1,is)=i
              coord(2,is)=j
            enddo
          enddo
          close(nfic2)
          goto 999
        else
          close(nfic2)
        endif
      endif
      call instxt(outfil,'LEC_Curve A DETECTE UNE ERREUR:')             #FR
c     call instxt(outfil,'LEC_Curve  DETECTED A ERROR:')                #GB
      call instxt(outfil,buf)
      call instxt(outfil,'On genere une grille reguliere')              #FR
c     call instxt(outfil,'We generate a regular grid')                  #GB
      call afftxt(outfil)
      call dring
      do i=1,dim
        leqobj(i,pto)=0
        mipobj(i,pto)=1
      enddo
      mapobj(1,pto)=nbc
      mapobj(2,pto)=nbl
      stpobj(1,pto)=1
      stpobj(2,pto)=1
      tyfobj(pto)=cartesienne_fonc
      if(nbl.eq.1.and.nbp.eq.1.and.(dim.eq.2.or.dim.eq.3))then ! courbe
        do i=1,nbc
          coord(dim,i)=0.
          coord(1,i)=i
          coord(2,i)=i
        enddo
        chfobj(pto)=courbe_fonc
      elseif(nbl.gt.1.and.nbp.eq.1.and.(dim.eq.2.or.dim.eq.3))then ! surface
        is=0
        do j=1,nbl
          do i=1,nbc
            is=is+1
            coord(dim,is)=0.
            coord(1,is)=i
            coord(2,is)=j
          enddo
        enddo
        chfobj(pto)=surface_fonc
      elseif(nbl.gt.1.and.nbp.gt.1.and.dim.eq.3)then ! volume
        is=0
        do k=1,nbp
          do j=1,nbl
            do i=1,nbc
              is=is+1
              coord(1,is)=i
              coord(2,is)=j
              coord(3,is)=k
            enddo
          enddo
        enddo
        chfobj(pto)=surface_fonc
      endif
999   continue
      if(dimm.eq.1)then   ! on n'a fourni que les ordonnees
        xmin=coord(1,1)
        xmax=coord(1,1)
        do i=2,nbs
          xmin=min(xmin,coord(1,i))
          xmax=max(xmax,coord(1,i))
        enddo
        do i=1,nbs
          coord(2,i)=coord(1,i)
          coord(1,i)=xmin+i*(xmax-xmin)/nbs
        enddo
      endif
      if(nbl.eq.1.and.nbp.eq.1.and.(dim.eq.2.or.dim.eq.3))then ! courbe
        ns=2  ! nombre de sommets par element
        do i=1,nbe 
          som(1,i)=i
          som(2,i)=i+1
          som(3,i)=0
          typ(i)=segment
          voi(1,i)=0
          voi(2,i)=0
          voi(3,i)=0
        enddo
        goto 20000  ! on ne calcule pas le voisinage
      elseif(nbl.gt.1.and.nbp.eq.1.and.(dim.eq.2.or.dim.eq.3))then ! surface
        ns=3  ! nombre de sommets par element
        is=0
        do j=1,nbl-1
          do i=1,nbc-1
            is=is+1
            som(1,is)=(j-1)*nbc+i    ! i  , j
            som(2,is)=(j-1)*nbc+i+1  ! i+1, j
            som(3,is)=j*nbc+i+1      ! i+1, j+1
            is=is+1
            som(1,is)=(j-1)*nbc+i    ! i  , j
            som(2,is)=j*nbc+i+1      ! i+1, j+1
            som(3,is)=j*nbc+i        ! i  , j+1
          enddo
        enddo
        do i=1,nbe
          typ(i)=triangle
        enddo
      elseif(nbl.gt.1.and.nbp.gt.1.and.dim.eq.3)then ! volume
        ns=4   ! nombre de sommets par element
        is=0
        do k=1,nbp-1
          do j=1,nbl-1
            do i=1,nbc-1
              is=is+1
              som(1,is)=(k-1)*nbc*nbl+(j-1)*nbc+i   ! i   ,j   ,k
              som(2,is)=(k-1)*nbc*nbl+(j-1)*nbc+i+1 ! i+1 ,j   ,k
              som(3,is)=(k-1)*nbc*nbl+j*nbc+i       ! i   ,j+1 ,k
              som(4,is)=k*nbc*nbl+j*nbc+i           ! i   ,j+1 ,k+1
              vol=volume4(som(1,is),coord,nbs)
              if(vol.le.0.)then
                print*,' i=',i,' j=',j,' k=',k,' volume1=',vol
              endif
              is=is+1
              som(1,is)=(k-1)*nbc*nbl+(j-1)*nbc+i   ! i   ,j   ,k
              som(2,is)=k*nbc*nbl+(j-1)*nbc+i+1     ! i+1 ,j   ,k+1
              som(3,is)=k*nbc*nbl+j*nbc+i           ! i   ,j+1 ,k+1
              som(4,is)=k*nbc*nbl+(j-1)*nbc+i       ! i   ,j   ,k+1
              vol=volume4(som(1,is),coord,nbs)
              if(vol.le.0.)then
                print*,' i=',i,' j=',j,' k=',k,' volume2=',vol
              endif
              is=is+1
              som(1,is)=(k-1)*nbc*nbl+(j-1)*nbc+i   ! i   ,j   ,k
              som(2,is)=(k-1)*nbc*nbl+(j-1)*nbc+i+1 ! i+1 ,j   ,k
              som(3,is)=k*nbc*nbl+j*nbc+i           ! i   ,j+1 ,k+1
              som(4,is)=k*nbc*nbl+(j-1)*nbc+i+1     ! i+1 ,j   ,k+1
              vol=volume4(som(1,is),coord,nbs)
              if(vol.le.0.)then
                print*,' i=',i,' j=',j,' k=',k,' volume3=',vol
              endif
              is=is+1
              som(1,is)=k*nbc*nbl+j*nbc+i+1         ! i+1 ,j+1 ,k+1
              som(2,is)=k*nbc*nbl+(j-1)*nbc+i+1     ! i+1 ,j   ,k+1
              som(3,is)=k*nbc*nbl+j*nbc+i           ! i   ,j+1 ,k+1
              som(4,is)=(k-1)*nbc*nbl+(j-1)*nbc+i+1 ! i+1 ,j   ,k
              vol=volume4(som(1,is),coord,nbs)
              if(vol.le.0.)then
                print*,' i=',i,' j=',j,' k=',k,' volume4=',vol
              endif
              is=is+1
              som(1,is)=k*nbc*nbl+j*nbc+i+1         ! i+1 ,j+1 ,k+1
              som(2,is)=(k-1)*nbc*nbl+j*nbc+i       ! i   ,j+1 ,k
              som(3,is)=(k-1)*nbc*nbl+j*nbc+i+1     ! i+1 ,j+1 ,k
              som(4,is)=(k-1)*nbc*nbl+(j-1)*nbc+i+1 ! i+1 ,j   ,k
              vol=volume4(som(1,is),coord,nbs)
              if(vol.le.0.)then
                print*,' i=',i,' j=',j,' k=',k,' volume5=',vol
              endif
              is=is+1
              som(1,is)=k*nbc*nbl+j*nbc+i+1         ! i+1 ,j+1 ,k+1
              som(2,is)=(k-1)*nbc*nbl+j*nbc+i       ! i   ,j+1 ,k
              som(3,is)=(k-1)*nbc*nbl+(j-1)*nbc+i+1 ! i+1 ,j   ,k
              som(4,is)=k*nbc*nbl+j*nbc+i           ! i   ,j+1 ,k+1
              vol=volume4(som(1,is),coord,nbs)
              if(vol.le.0.)then
                print*,' i=',i,' j=',j,' k=',k,' volume6=',vol
              endif
            enddo
          enddo
        enddo
        do i=1,nbe
          typ(i)=tetraedre
        enddo
      else
        call instxt(outfil,'LEC_Curve A DETECTE UNE INCOHERENCE:')      #FR
        call instxt(outfil,'  On ne comprend que:')                     #FR
c       call instxt(outfil,'LEC_Curve DETECTED A MISTAKE:')             #GB
c       call instxt(outfil,'  WE only understand:')                     #GB
        buf='if(nbl=1 & nbp=1 &(dim = 2 | dim = 3))then COURBE'
        call instxt(outfil,buf)
        buf='if(nbl > 1 & nbp = 1 & (dim = 2 | dim = 3))then SURFACE'
        call instxt(outfil,buf)
        buf='if(nbl > 1 & nbp > 1 & dim = 3)then  VOLUME'
        call instxt(outfil,buf)
        write(buf,'(a,i2,a,i6,a,i6,a,i9)')
     +     '    dim=',dim,' nbc=',nbc,' nbl=',nbl,' nbp=',nbp 
        call instxt(outfil,buf)
        call afftxt(outfil)
        call dring
        status=1 
        return
      endif

c     pour les surfaces et les volumes: creation des voisinages
      nhcod=nbe
      hcod=0
      arets=0
      call aldyalc(m,nhcod,hcod,'lec_c hcod')       ! hcode 
      if(hcod.le.0)then
        call instxt(outfil,'LEC_C:ERREUR D''ALLOCATION HCOD')           #FR
        call instxt(outfil,'  Pas de voisinage de calcule')             #FR
c       call instxt(outfil,'LEC_C:ALLOCATOR ERROR   HCOD')              #GB
c       call instxt(outfil,'  No computing neighbouring')               #GB
        call afftxt(outfil)
        call dring
        do i=1,nbe
          do k=1,ns
            voi(k,i)=0
          enddo
        enddo
        goto 20000
      endif  
      call aldyalc(m,ns*nbe,arets,'lec_c arets')
      if(arets.le.0)then
        call aldydl(m,hcod)
        call instxt(outfil,'LEC_C:ERREUR D''ALLOCATION ARETS')          #FR
c       call instxt(outfil,'LEC_C:ALLOCATOR ERROR   ARETS')             #GB
        call instxt(outfil,'  Pas de voisinage de calcule')             #FR
c       call instxt(outfil,'  No computing neighbouring')               #GB
        call afftxt(outfil)
        call dring
        do i=1,nbe
          do k=1,ns
            voi(k,i)=0
          enddo
        enddo
        goto 20000
      endif
      call qnu_voisins(ns,nbe,typ,som,voi,refe
     +                  ,nhcod,m(hcod),m(arets)
     +                  ,coord,nbs,dim)
      call aldydl(m,hcod)
      call aldydl(m,arets)
20000 continue
      do i=1,nbe 
        flg(i)=-1    ! flag des aretes et faces tracables dans les elements
        do k=1,2
          reff(k,i)=0
        enddo
        nume(i)=i   ! numero original de l'element 
        orig(i)=0 
      enddo
      do i=1,nbs
        num(i)=i    ! numero original du point
      enddo
      call extr_msh3(pto,coord,som,nbs,nbe,dim,ns)
      end
