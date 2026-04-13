      logical function on_arete(pt,coord,som,voi,nbs,nbe,nue,nuf
     +                         ,ptctyp,d1,d2)
      character*2 ptctyp
      real pt(3),d1(3),d2(3)
      integer nbs,nbe,nue,nuf
      real coord(3,nbs)
      integer som(4,nbe),voi(4,nbe)
c     teste si pt appartenant a nue est sur une arete 
c      renvoie d1 d2 directions de la peau si ptctyp= 'PS'
      real volume,volume4
      external volume,volume4
        
      real pp(3,2),p(3,3),mv1,mv2
      real vol,bar(4)
      integer i,j,k,nu,a(2),nuf1(4),nup
      integer next3(3),preced3(3)
      integer nusf(3,4)  ! numero des 3 sommets d'une face 
      integer nuaf(3,4)  ! numero des 3 aretes d'une face 
      integer nusa3(2,6) ! numero des 2 sommets des 6 aretes d'un tetra
      integer nufa(2,6)  ! numero des 2 faces adjacentes a une arete
      real eps
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nuaf/6,4,5 ,2,6,3 ,5,1,3 ,1,4,2/
      data nusa3/1,2, 1,3, 1,4, 2,3, 2,4, 3,4/
      data nufa/4,3, 2,4, 3,2, 4,1, 1,3, 2,1/
      data next3/2,3,1/
      data preced3/3,1,2/
      
      eps=1.e-3
      on_arete=.false.
cx      if(voi(nuf,nue).ne.0)then
cx        return
cx      endif
c     de quel sommet de nue pt est'il le plus proche
      vol=volume4(som(1,nue),coord,nbs)
c     cordonnees barycentriques      
      bar(1)=volume(pt,coord(1,som(2,nue))
     +        ,coord(1,som(3,nue)),coord(1,som(4,nue)) )/vol
      bar(2)=volume(coord(1,som(1,nue)),pt
     +        ,coord(1,som(3,nue)),coord(1,som(4,nue)) )/vol
      bar(3)=volume(coord(1,som(1,nue)),coord(1,som(2,nue))
     +        ,pt,coord(1,som(4,nue)) )/vol
      bar(4)=volume(coord(1,som(1,nue)),coord(1,som(2,nue))
     +        ,coord(1,som(3,nue)),pt )/vol
      nbnul=0
      do i=1,4
        if(bar(i).lt.eps)then
          nbnul=nbnul+1
          nuf1(nbnul)=i
        endif
      enddo
      do i=1,4
        if(bar(i).ge.0.)then
          nup=i
cx        else
cx          print*,'ON_ARETE:nue=',nue,' vol=',vol,' bar=',bar
cx     +          ,' nbnul=',nbnul
        endif
      enddo
      if(nbnul.eq.2)then ! p est sur une arete 
        print*,'ON_ARETE:POINT CRITIQUE 3D "',ptctyp,'" SUR ARETE PEAU'
     +      ,nuf,' de',nue,'  ; cbary= ',bar
        on_arete=.true.
cx        if(ptctyp.eq.'PS')then
cxc         direction de la peau  
cx          do nua=1,6
cx            if( (nuf1(1).eq.nufa(1,nua).and.nuf1(2).eq.nufa(2,nua))
cx     +      .or.(nuf1(2).eq.nufa(1,nua).and.nuf1(1).eq.nufa(2,nua)))then
cx               goto 1
cx            endif 
cx          enddo
cx          print*,'ON_ARETE ERREUR'
cx1         continue
cx          do k=1,3
cx            d1(k)=coord(k,som(nusa3(1,nua),nue))
cx     +           -coord(k,som(nusa3(2,nua),nue))
cx            d2(k)=-d1(k)
cx          enddo
cx          mv1=sqrt(d1(1)**2+d1(2)**2+d1(3)**2)
cx          do k=1,3
cx            d1(k)=d1(k)/mv1
cx            d2(k)=d2(k)/mv1
cx          enddo
cx          print*,'        d1=',d1,' d2=',d2
cx        endif
        return
      elseif(nbnul.eq.3)then
c       ici  p est tres pres d'un sommet 
        a(1)=som(nusa3(1,nuf),nue)
        a(2)=som(nusa3(2,nuf),nue)
        on_arete=.true.
        print*,'ON_ARETE:POINT CRITIQUE 3D "',ptctyp,'" SUR SOMMET PEAU'
     +       ,nup,' de',nue,'  pt= ',som(nup,nue)
cx        if(ptctyp.eq.'PS')then
cxc         directions de la peau  a(1),a(2)
cx          do k=1,3
cx            d1(k)=coord(k,a(1))-coord(k,a(2))
cx          enddo
cx          mv1=sqrt(d1(1)**2+d1(2)**2+d1(3)**2)
cx          do k=1,3
cx            d1(k)=d1(k)/mv1
cx          enddo
cx          nu=nue
cx          k=nup
cx2         continue
cx          a(1)=som(nusa3(1,k),nu)
cx          a(2)=som(nusa3(2,k),nu)
cx          nu=abs(voi(preced3(k),nu))
cx          if(nu.ne.0)then
cxc           recherche l'arete opposee a l'arete d'entree
cx            do i=1,3
cx              if(som(i,nu).eq.a(2).and.som(next3(i),nu).eq.a(1))then
cx                k=i
cx                goto 2
cx              endif
cx            enddo
cx          else
cxc           direction de la peau a(1),a(2)
cx            do k=1,3
cx              d2(k)=coord(k,a(1))-coord(k,a(2))
cx            enddo
cx            mv2=sqrt(d2(1)**2+d2(2)**2+d2(3)**2)
cx            do k=1,3
cx              d2(k)=d2(k)/mv2
cx            enddo
cx            print*,'        d1=',d1,' d2=',d2
cx          endif
cx        endif
      endif
      end
