      subroutine vois_peau(nue,nuf,a,nuv,nufv,som,voi,nbe)
      integer nbe,nue,nuf,a,nuv,nufv
      integer som(4,nbe),voi(4,nbe)
c     cherche nuv le voisin de nue par l'arete a de la face nuf,
c                           ayant sa face nufv sur la peau.
c     in:
c       nue,nuf,a
c       som,voi,nbe
c     out:
c       nuv,nufv
c =============================================================================
      integer i,n,s3(3),s2(2)
      integer nusa(2,3) ! numero des 2 sommets de l'arete d'un triangle
      integer nusa4(2,6) ! numero des 2 sommets de l'arete d'un tetraedre
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      integer nufa(2,6) ! numero des 2 faces adjacentes par l'arete 
      data nusa/1,2 ,2,3 ,3,1/
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data nufa /4,3 ,2,4 ,3,2 ,4,1 ,1,3 ,2,1/
      data nusa4/1,2 ,1,3 ,1,4 ,2,3 ,2,4 ,3,4/

      do i=1,3   ! les 3 sommets de la face de la peau 
        s3(i)=som(nusf(i,nuf),nue)
      enddo
      s2(1)=s3(nusa(1,a))       ! les 2 sommets de l'arete 
      s2(2)=s3(nusa(2,a))
c     numero de la face adjacente a nuf / a l'arete s2      
       do n=1,6
         if(som(nusa4(1,n),nue).eq.s2(1)
     +                     .and.som(nusa4(2,n),nue).eq.s2(2)
     +   .or.som(nusa4(1,n),nue).eq.s2(2)
     +                     .and.som(nusa4(2,n),nue).eq.s2(1)
     +   )then
           goto 2
         endif
       enddo
      nuv=0
      return

2     continue
c     n=numero de l'arete s2 dans le tetraedre nue
      nufv=nuf
      nuv=nue

100   continue
      if(nufa(1,n).eq.nufv)then    ! on prend l'autre face adjacente 
        nufv=nufa(2,n)
      else
        nufv=nufa(1,n)
      endif
c     nufv=numero de la face par laquelle on prendra le voisin
      if(nuv.ne.0)then
        if(voi(nufv,nuv).ne.0)then
          do i=1,4   ! cherche le voisin et le numero de la face commune dans le voisin
            if(abs(voi(i,abs(voi(nufv,nuv)))).eq.nuv)then
              nuv=abs(voi(nufv,nuv))
              nufv=i
              goto 1
            endif
          enddo
          nuv=0
          return

1         continue
          do n=1,6
           if( som(nusa4(1,n),nuv).eq.s2(1)
     +        .and.som(nusa4(2,n),nuv).eq.s2(2)
     +     .or.som(nusa4(1,n),nuv).eq.s2(2)
     +        .and.som(nusa4(2,n),nuv).eq.s2(1)
     +     )then
             goto 3
           endif
          enddo
          nuv=0
          return

3         continue
c         n=numero de l'arete s2 dans le tetraedre nuv
          if(nuv.ne.nue)then
            goto 100
          endif
          nuv=0
        endif
      endif
      end
