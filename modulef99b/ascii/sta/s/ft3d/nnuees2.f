      subroutine nnuees2(points,poids,n,dim,bary,nbelm,nbcluster
     +    ,cluster,resmin)
      integer n,nbcluster,dim
      integer cluster(n),nbelm(nbcluster)
      real points(dim,n),bary(dim,nbcluster)
      real poids(n),resmin
c    
c     en entree n points x,y,z 
c               et nbcluster barycentres initiaux bary(dim,*)
c     en sortie les nbcluster barycentres trouves  bary(dim,*)
c        cluster(i) pointe sur le cluster auquel 
c                le point point(dim,i) appartient
              
      integer mxcluster
      parameter(mxcluster=256)
      real infini
      parameter(infini=1.e+30)
       
c     ancient barycentre
      real old_bary(3,mxcluster)
      real d,dmin,d2,rap
      real residu_old,residu
      integer i,j,k,kk,l,mm,nbiter,im,iclas,ii
      integer nmi,nma
c     cluster vvide
      logical vvide

      print*,'                     NUEES2  resmin=',resmin
      if(nbcluster.gt.mxcluster)then
        print*,' NUEES2: LE NOMBRE DE CLUSTERS DEMANDE EST TROP GRAND'
        print*,'   ',nbcluster,' >',mxcluster
        return
      elseif(n.le.nbcluster)then
        print*,'NUEES2:'
     +    ,nbcluster,'CLUSTERS SONT DEMANDES, ET ON A SEULEMENT'
     +    ,n,' SIMPLEXES ?'
        do i=1,n
          do kk=1,dim
            bary(kk,i)=points(kk,i)
          enddo
          cluster(i)=i
        enddo
        do i=n+1,nbcluster
          do kk=1,dim
            bary(kk,i)=0.
          enddo
          cluster(i)=0
        enddo
        return
      endif

c     calcul des barycentres
      do i=1,nbcluster
        do kk=1,dim
          bary(kk,i)=0.
        enddo
        nbelm(i)=0
      enddo
      do i=1,n
        k=cluster(i)
        do kk=1,dim
          bary(kk,k)=bary(kk,k)+points(kk,i)
        enddo
        nbelm(k)=nbelm(k)+1
      enddo
      do k=1,nbcluster
        do kk=1,dim
          if(nbelm(k).gt.0.) bary(kk,k)=bary(kk,k)/nbelm(k)
        enddo
      enddo
c     init des ancients barycentres
      do k=1,nbcluster
        nbelm(k)=0       ! nombre d'elements par cluster
      enddo
      do i=1,n
        L=cluster(i)     ! init (l,dmin) sur son ancien cluster
        nbelm(L)=nbelm(L)+1
      enddo

c      print*,'nombre de cluster initialises:',nbcluster
c     grande boucle d'iteration
      vvide=.false.
      nbiter=0
9999  continue
      nbiter=nbiter+1
      print*,'*************************** iteration: ',nbiter
      do k=1,nbcluster
        do kk=1,dim
          old_bary(kk,k)=bary(kk,k)
        enddo
      enddo
c     raz des nouveaux barycentres
      nmi=nbelm(1)
      nma=nbelm(1)
      do i=1,nbcluster
        do kk=1,dim
          bary(kk,i)=0.
        enddo
        nmi=min(nmi,nbelm(i))
        nma=max(nma,nbelm(i))
        nbelm(i)=0            ! nombre d'elements par cluster
      enddo
      if(nmi.gt.0)then
        rap=nma/float(nmi)
        print*,'   Rapport:',rap
      endif
      do i=1,n
         dmin=infini
         do kk=1,nbcluster
            d2=0.
            do k=1,dim
              d2=d2+(points(k,i)-old_bary(k,kk))**2  ! distance du point au barycentre
            enddo
            d2=d2*poids(i)
            if(d2.le.dmin)then
              L=kk
              dmin=d2
            endif
         enddo
        cluster(i)=L  ! affect le point i au cluster l  ( le plus proche)
        do k=1,dim
          bary(k,L)=bary(k,L)+points(k,i)   ! barycentre 
        enddo
        nbelm(L)=nbelm(L)+1
      enddo
c
      print*,'calcul des nouveaux barycentres dim=',dim
      do k=1,nbcluster
        if(nbelm(k).ne.0)then
          do kk=1,dim
            bary(kk,k)=bary(kk,k)/nbelm(k)
          enddo
        endif
      enddo
c
c      print*,'teste si cluster vide?'
      do k=1,nbcluster
        if(nbelm(k).eq.0)then
7         continue
c         k est un cluster vide
          vvide=.true.
c         on choisi le cluster de plus grand nombre d'elements
          im=0
          l=1
          do  mm=1,nbcluster
            if(nbelm(mm).ge.im)then
              l=mm
              im=nbelm(l)
            endif
          enddo
          if(im.le.2)then
c            on ne peut couper le cluster
             do kk=1,dim
               bary(kk,k)=0.
             enddo
             vvide=.false.
             print*,'    cluster vide ',k
             goto 6
          endif
          print*,' cluster vide ',k,' :on coupe en deux le cluster ',l
     &   ,' ayant ',nbelm(l),' elements'
c         on affect a k et l 2 points distincts de l
          nbelm(L)=nbelm(L)/2
          nbelm(k)=1
          iclas=0
          do i=1,n
            if(cluster(i).eq.L)then
              if(iclas.eq.0)then
                do kk=1,dim
                  bary(kk,k)=points(kk,i)
                enddo
                cluster(i)=k    ! on met i dans cluster k
                iclas=iclas+1
              elseif(iclas.eq.1)then
                do kk=1,dim
                  bary(kk,L)=points(kk,i)
                enddo
                cluster(i)=L    ! on met i dans cluster L
                iclas=iclas+1
              else
                cluster(i)=0    ! i n'appartient a aucun cluster
              endif
              d=0.
              do kk=1,dim
                d=d+(bary(kk,k)-bary(kk,L))**2
              enddo
              d=sqrt(d)/residu_old
              if(d.gt.nbcluster*resmin)then
                 goto 6 ! deplacement assez grand
              else
                iclas=1
              endif
            endif
          enddo
          print*,'    ON N"A PAS PU COUPER LE CLUSTER',l
          nbelm(L)=1
          nbelm(k)=0
          goto 7
        endif
6       continue
      enddo
c
c      print*,'nouveaux dans anciens'
      residu=0.
      do k=1,nbcluster
        d=0
        do kk=1,dim
          d=d+(old_bary(kk,k)-bary(kk,k))**2
        enddo
        residu=residu+sqrt(d)
      enddo
      if(nbiter.eq.1)then
        residu_old=residu
      endif
      residu=residu/residu_old
      residu_old=residu

      print*,'residu=',residu
c
c     testes pour iteration suivante
      if(residu.gt.resmin .or. vvide)then
        if(vvide)then
          print*,'il y a eu des clusters vides : on itere'
        endif
        goto 9999
      endif
      end
