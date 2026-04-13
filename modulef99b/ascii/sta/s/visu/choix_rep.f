      subroutine choix_rep(vx,vy,n,verti)
      real vx(3),vy(3),n(3)
      integer verti
c     choisi vx vy au mieux connaissant la verticale verti et la normale n
c==============================================================================
      integer i,k,nz
      integer next3(5)
      real vv(3) ! verticale 
      real mini,nxv
      real epsillon
      data epsillon/1.e-6/
      data next3/2,3,1,2,3/


      
      do i=1,3
        vv(i)=0.
        if(i.eq.verti) vv(i)=1. ! vecteur vertical
      enddo
      nxv=n(1)*vv(1)+n(2)*vv(2)+n(3)*vv(3)
      nz=0
      do i=1,3
        vy(i)=vv(i)-nxv*n(i) ! projection de vv sur plan n
        if(abs(vy(i)).le.epsillon)nz=nz+1
      enddo
      if(nz.ne.3)then ! si la projection n'est pas nulle
        call nrmvct(vy,vy)
        call prdvct(vy,n,vx)
        call nrmvct(vx,vx)
        return
      endif

       
      nz=0 ! nombre de composantes nulles de la normale
      do i=1,3   
        if(abs(n(i)).le.epsillon)nz=nz+1
      enddo

      goto (10,11,12,13),nz+1
        print*,'ERREUR:choix_rep: nz',nz

13    continue ! nz=3 
        print*,'ERREUR:choix_rep: n=0 ?.......'
        return

12    continue ! nz=2 
        k=0
        do i=1,3
          vx(i)=0.
          vy(i)=0.
          if(abs(n(i)).le.epsillon)then
            k=k+1
            if(k.eq.1)vx(i)=1.
            if(k.eq.2)vy(i)=1.
          endif
        enddo
        return

11    continue ! nz=1 
        k=0
        do i=1,3
          vx(i)=0.
          if(abs(n(i)).le.epsillon)then
           vx(i)=1.
          endif
        enddo
        call prdvct(n,vx,vy)
        call nrmvct(vy,vy)
        return

10    continue ! nz=0 
        vv(1)=0.
        vv(2)=1.
        vv(3)=0.
        call prdvct(vv,n,vx)
        call nrmvct(vx,vx)
        call prdvct(n,vx,vy)    ! 3iem axe 
        call nrmvct(vy,vy)
      end
