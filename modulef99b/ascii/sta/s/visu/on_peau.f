      logical function on_peau(pt,coord,som,voi,nbs,nbe,nue
     +                         ,ptctyp,d1,d2)
      character*2 ptctyp
      real pt(2),d1(2),d2(2)
      integer nbs,nbe,nue
      real coord(2,nbs)
      integer som(4,nbe),voi(4,nbe)
c     teste si pt appartenant a nue est sur la peau
c      renvoie d1 d2 directions de la peau si ptctyp= 'PS'
      real surface
      external surface
        
      real d,dist,pp(2,2),p(2,3),perimetre,mv1,mv2
      integer i,j,k,nu,a(2),nuf1,nup
      integer next3(3),preced3(3)
      integer nusa(2,3)  ! numero des 2 sommets de l'arete d'un triangle
      data nusa/1,2 ,2,3 ,3,1/
      data next3/2,3,1/
      data preced3/3,1,2/

c     de quel sommet de nue pt est'il le plus proche
      dist=1.e+30
      perimetre=0.
      do i=1,3  !  pour les 3 sommets du triangle
        p(1,i)=coord(1,som(i,nue))
        p(2,i)=coord(2,som(i,nue))
        d=sqrt( (pt(1)-coord(1,som(i,nue)))**2
     +         +(pt(2)-coord(2,som(i,nue)))**2 )
        perimetre=perimetre+sqrt(
     +             (coord(1,som(i,nue))-coord(1,som(next3(i),nue)))**2
     +           + (coord(2,som(i,nue))-coord(2,som(next3(i),nue)))**2 )
        if(d.lt.dist)then
          nup=i
          dist=d
        endif
      enddo
      if(dist.gt.1.e-3*perimetre)then ! p est loin d'un sommet
c       le point pt est'il tres pres  d'une arete de peau
        do nuf1=1,3
          if(voi(nuf1,nue).eq.0)then  ! l'arete nuf1 du triangle est frontiere
            do j=1,2  ! les 2 sommets de l'arete
              do k=1,2
                pp(k,j)=coord(k,som(nusa(j,nuf1),nue))
              enddo
            enddo
            if (surface(pp(1,1),pp(1,2),pt,2)
     +      .le.1.e-4*surface(p(1,1),p(1,2),p(1,3),2))then
c             point sur arete frontiere on n'en tient pas compte
              print*,'POINT CRITIQUE 2D "',ptctyp,'" SUR ARETE PEAU'
     +          ,nuf1,' de',nue,'  ; extrm= '
     +          ,som(nusa(1,nuf1),nue),som(nusa(2,nuf1),nue)
              if(ptctyp.eq.'PS')then
c               direction de la peau  som(nusa(1,nuf1),nue),som(nusa(2,nuf1),nue)
                do k=1,2
                  d1(k)=coord(k,som(nusa(1,nuf1),nue))
     +                 -coord(k,som(nusa(2,nuf1),nue))
                  d2(k)=-d1(k)
                enddo
                mv1=sqrt(d1(1)**2+d1(2)**2)
                do k=1,2
                  d1(k)=d1(k)/mv1
                  d2(k)=d2(k)/mv1
                enddo
                print*,'        d1=',d1,' d2=',d2
              endif
              on_peau=.true.
              return
            endif
          endif
        enddo
      endif

c     ici  p est tres pres du sommet l
c     on prend une arete passant par l : arete numero l
c     nu=voisin par cette arete
      nu=nue
      k=nup
1     continue   ! tourne autour de pt
      a(1)=som(k,nu)
      a(2)=som(next3(k),nu)
      nu=abs(voi(k,nu))
      if(nu.ne.0)then
c        print*,'    som(',nu,')=',(som(j,nu),j=1,3)
c     +              ,' vois=',(voi(j,nue),j=1,3)
        if(nu.eq.nue)then  ! on a fait le tour sans trouver de frontiere
          on_peau=.false.
        else
c         recherche l'arete opposee a l'arete d'entree
          do i=1,3
            if(som(i,nu).eq.a(2).and.som(next3(i),nu).eq.a(1))then
              k=next3(i)
              goto 1
            endif
          enddo
          print*,'ON_PEAU A UN PROBLEME nue=',nue,' nu=',nu
     +          ,' nup=',nup,' a=',a
          print*,'    som(nue)=',(som(j,nue),j=1,3)
          print*,'    som(nu) =',(som(j,nu),j=1,3)
          do k=1,2
            d1(k)=coord(k,a(1))-coord(k,a(2))
            d2(k)=coord(k,a(1))-coord(k,a(2))
          enddo
          mv1=sqrt(d1(1)**2+d1(2)**2)
          mv2=sqrt(d2(1)**2+d2(2)**2)
          do k=1,2
            d1(k)=d1(k)/mv1
            d2(k)=d2(k)/mv2
          enddo
          on_peau=.true.
        endif
      else
c       pt est tres pres d'un point de la frontiere
        on_peau=.true.
        print*,'POINT CRITIQUE 2D "',ptctyp,'" SUR SOMMET PEAU'
     +       ,nup,' de',nue,'  ; pt= ',som(nup,nue)
        if(ptctyp.eq.'PS')then
c         directions de la peau  a(1),a(2)
          do k=1,2
            d1(k)=coord(k,a(1))-coord(k,a(2))
          enddo
          mv1=sqrt(d1(1)**2+d1(2)**2)
          do k=1,2
            d1(k)=d1(k)/mv1
          enddo
          nu=nue
          k=nup
2         continue
          a(1)=som(preced3(k),nu)
          a(2)=som(k,nu)
          nu=abs(voi(preced3(k),nu))
          if(nu.ne.0)then
c           recherche l'arete opposee a l'arete d'entree
            do i=1,3
              if(som(i,nu).eq.a(2).and.som(next3(i),nu).eq.a(1))then
                k=i
                goto 2
              endif
            enddo
          else
c           direction de la peau a(1),a(2)
            do k=1,2
              d2(k)=coord(k,a(1))-coord(k,a(2))
            enddo
            mv2=sqrt(d2(1)**2+d2(2)**2)
            do k=1,2
              d2(k)=d2(k)/mv2
            enddo
            print*,'        d1=',d1,' d2=',d2
          endif
        endif
      endif
      end
