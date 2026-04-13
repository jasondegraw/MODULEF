      subroutine gen_sec(pto,nbi,nbsi,nbs,nbe,occ,typ,som,flg,coord
     +     ,solu1,solu2,solu3
     +     ,selm,scoord,ssolu1,ssolu2,ssolu3,dimm
     +     ,typagg,nbcc1,nbcc2,nbcc3)
      integer pto,nbi,nbsi,nbs,nbe,typagg(3),nbcc1,nbcc2,nbcc3
      integer occ(nbi),typ(nbsi),som(4,nbsi),flg(nbsi)
      integer selm(nbi),dimm
      real coord(dimm,nbsi),scoord(3,nbsi)
      real solu1(nbsi),solu2(nbcc2,nbsi),solu3(nbcc3,nbsi)
      real ssolu1(nbsi),ssolu2(3,nbsi),ssolu3(9,nbsi)
      include 'td2d.ins'
      include 'bds.ins'
c================================================================
      integer i,j,k,kk,ptoc
      integer mx
      real xxx(3),yyy(3),zzz(3),p(4),mat(4,4)
      integer nbhcd
      parameter(nbhcd=1024)
      integer hcd(0:nbhcd-1)
      integer nbpoc,w1,w2
      real reps,dmax
         
      reps=1.e-5       
      mx=0
      nbs=nbsi
      nbe=0
      if(nbsi.eq.0.or.nbi.eq.0)then
        print*,'WARNING:GEN_SEC ne fait rien...',nbi,nbsi
        call dring
        return
      endif
      do i=1,nbi
        ptoc=occ(i) ! pointeur sur element suivant 
        if(ptoc.lt.0)then
          ptoc=abs(ptoc)
          if(selm(i).eq.triangle)then
            nbe=nbe+1
            if(nbe.gt.nbsi)then
              print*,'GEN_sec nbe > nbsi',nbsi
              nbe=nbe-1
              call dring
            endif
            flg(nbe)=-1
            typ(nbe)=triangle
            do k=1,3
              som(k,nbe)=ptoc+k-1
              mx=max(mx,ptoc+k-1)
            enddo
            som(4,nbe)=0
          elseif(selm(i).eq.quadrangle)then
            nbe=nbe+1
            flg(nbe)=0
            if(nbe.ge.nbsi)then
              print*,'GEN_sec nbe >= nbsi',nbsi
              nbe=nbe-2
              call dring
            endif
            call setbit(1,flg(nbe),oui)
            call setbit(2,flg(nbe),oui)
            call setbit(3,flg(nbe),non)
            typ(nbe)=triangle
            do k=1,3
              som(k,nbe)=ptoc+k-1
              mx=max(mx,ptoc+k-1)
            enddo
            som(4,nbe)=0
            nbe=nbe+1
            flg(nbe)=0
            call setbit(1,flg(nbe),non)
            call setbit(2,flg(nbe),oui)
            call setbit(3,flg(nbe),oui)
            typ(nbe)=triangle
            som(1,nbe)=ptoc
            som(2,nbe)=ptoc+2
            som(3,nbe)=ptoc+3
            som(4,nbe)=0
             mx=max(mx,ptoc+3)
          else
            print*,'WARNING:GEN_SEC: typ inconnu?',selm(i)
            call dring
          endif
        endif
      enddo
c      print*,'gen_sec: nbs=',nbs,' nbe=',nbe,' mx=',mx
      if(g_sect.eq.0)then  ! section
c       rotation de la section pour la mettre dans le plan xoy
        do k=1,3
          zzz(k)=planco(k,fmark)    ! normale au plan 
        enddo
c       choix du vecteur xxx yyyy
        call choix_rep(xxx,yyy,zzz,verti(fmark))
c        print*,'gen_sec: xxx=',xxx
c        print*,'gen_sec: yyy=',yyy
c        print*,'gen_sec: zzz=',zzz
c       ici xxx,yyy,zzz forment un repere orthonorme de le section
        call matuni(mat)
        do k=1,3
          mat(1,k)=xxx(k)
          mat(2,k)=yyy(k)
          mat(3,k)=zzz(k)
        enddo
        p(4)=1.
        do i=1,nbs
          do k=1,3
            p(k)=scoord(k,i)
          enddo
          call trsfo1(p,mat)
          do k=1,2
            coord(k,i)=p(k)
          enddo
          if(nbcc1.gt.0.and.typagg(1).eq.solu_som)then
            solu1(i)=ssolu1(i)
          endif
          if(nbcc2.gt.0.and.typagg(2).eq.solu_som)then
            do k=1,3
              p(k)=ssolu2(k,i)
            enddo
            call trsfo1(p,mat)
            do k=1,nbcc2
              solu2(k,i)=p(k)
            enddo
          endif
          if(nbcc3.gt.0.and.typagg(3).eq.solu_som)then
            solu3(1,i)=ssolu3(1,i)
            solu3(2,i)=ssolu3(2,i)
            solu3(3,i)=ssolu3(4,i)
            solu3(4,i)=ssolu3(5,i)
          endif
        enddo
        if(nbcc1.gt.0.and.typagg(1).eq.solu_elm)then
          do i=1,nbe
            solu1(i)=ssolu1(i)  ! solution scalaire aux elements
          enddo
        endif
        if(nbcc2.gt.0.and.typagg(2).eq.solu_elm)then    ! vectorielle  aux elements
          do i=1,nbe
            do k=1,3
              p(k)=ssolu2(k,i)
            enddo
            call trsfo1(p,mat)
            do k=1,nbcc2
              solu2(k,i)=p(k)
            enddo
          enddo
        endif
        if(nbcc3.gt.0.and.typagg(3).eq.solu_elm)then  ! tensorielle  aux elements
          do i=1,nbe
            solu3(1,i)=ssolu3(1,i)
            solu3(2,i)=ssolu3(2,i)
            solu3(3,i)=ssolu3(4,i)
            solu3(4,i)=ssolu3(5,i)
          enddo
        endif
        call qextrm(coord,nbs,2,pto)
      else
        do i=1,nbs
          do k=1,3
            coord(k,i)=scoord(k,i)
          enddo
          if(nbcc1.gt.0.and.typagg(1).eq.solu_som)then
            solu1(i)=ssolu1(i)   !  scalaire
          endif
          if(nbcc2.gt.0.and.typagg(2).eq.solu_som)then
            do k=1,nbcc2
              solu2(k,i)=ssolu2(k,i)  ! vectorielle
            enddo
          endif
          if(nbcc3.gt.0.and.typagg(3).eq.solu_som)then
            do k=1,nbcc3
              solu3(k,i)=ssolu3(k,i)  ! tensorielle
            enddo
          endif
        enddo
        if(nbcc1.gt.0.and.typagg(1).eq.solu_elm)then
          do i=1,nbe
            solu1(i)=ssolu1(i)   ! solution scalaire aux elements
          enddo
        endif
        if(nbcc2.gt.0.and.typagg(2).eq.solu_elm)then
          do i=2,nbe
            do k=1,nbcc2
              solu2(k,i)=ssolu2(k,i)    ! solution vectorielle aux elements
            enddo
          enddo
        endif
        if(nbcc3.gt.0.and.typagg(3).eq.solu_elm)then
          do i=3,nbe
            do k=1,nbcc3
              solu3(k,i)=ssolu3(k,i)      ! solution tensorielle aux elements
            enddo
          enddo
        endif
        call qextrm(coord,nbs,3,pto)
      endif
      call aldyalc(m,nbs,w1,'gen_sec w1')
      call aldyalc(m,nbs,w2,'gen_sec w2')
      dmax=-1.
      do k=1,dimm
        dmax=max(dmax,extrem(2,k,pto)-extrem(1,k,pto)) ! encombrement
      enddo
c      reps=min(reps,dmax*1.e-5)
c      print*,' reps=',reps,' w1=',w1,' w2',w2,' nbs',nbs
      call compss(dimm,coord,nbs,m(w1),m(w2),reps,hcd,nbhcd,nbpoc)
      j=0
      do i=1,nbs
       if(m(w2+i-1).eq.i) then
          j=j+1
          m(w2+i-1)=j
          do k=1,dimm
            coord(k,j)=coord(k,i)         ! decalage des cooordonnees
          enddo
          if(nbcc1.gt.0.and.typagg(1).eq.solu_som)then
            solu1(j)=solu1(i)    ! decalage solution scalaire aux sommets
          endif
          if(nbcc2.gt.0.and.typagg(2).eq.solu_som)then
            do k=1,nbcc2
              solu2(k,j)=solu2(k,i)    ! decalage solution vectorielle
            enddo
          endif
          if(nbcc3.gt.0.and.typagg(3).eq.solu_som)then
            do k=1,nbcc3
              solu3(k,j)=solu3(k,i)    ! decalage solution tensorielle
            enddo
          endif
        else
          m(w2+i-1)=m(w2+m(w2+i-1)-1)
        endif
      enddo
      print *,'GEN_SEC: nb de point supprime (double ) ',nbpoc,nbs-j
     +         ,' pour eps=',reps
      print*,'           Il en reste:',j,' dimm=',dimm,' nbe=',nbe
      do i=1,nbe
        do k=1,dimm+1
          if(som(k,i) .gt. 0 .and. som(k,i) .le. nbs )then
            som(k,i)=m(w2+som(k,i)-1)  ! decalage des sommets
c          else
c            print*,'gen_sec: i=',i,' som=',(som(kk,i),kk=1,dimm+1)
          endif
        enddo
      enddo
      call aldydl(m,w1)  
      call aldydl(m,w2)
      nbs = j
c      print*,'Fin de gen_sec nbs='  ,nbs
      end
