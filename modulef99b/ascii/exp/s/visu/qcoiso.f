      subroutine qcoiso(ptf)
      integer ptf
      include'td2d.ins'
c     calcul les nbcol couleurs dans tciso et les nbciso valeurs correspondantes
c      tciso(i) correspond a la couleur de la valeur tviso(i)
c      pour la fenetre ptf
c      avec:    i=dicho(tviso,nbciso,v)
c ======================================================================
      external zfndtc
      integer  zfndtc
      real v1,v2,rr,dd
      real c(3,maxiso+2),cc(3),c1(3),c2(3),stepv,stepc(3),vv,dv,dc(3)
      integer i,j,k,n,rgbhsl,nn(maxbas)
      real eps
      parameter(eps=0.01)
      
c      print*,'-------------------------------------------'
      if(ptf.le.0)return
c     verification de la non identitee des valeurs
      dd=abs(vmaso(ptf)-vmiso(ptf))
      do i=1,nbvals(ptf)-1
         if(valbas(i,ptf).ge.valbas(i+1,ptf))then
           valbas(i+1,ptf)=valbas(i,ptf)+eps*dd
         endif
      enddo
      do i=1,nbvals(ptf)-1
        vmiso(ptf)=min(vmiso(ptf),valbas(i,ptf))
        vmaso(ptf)=max(vmaso(ptf),valbas(i,ptf))
      enddo

      i=0
      do j=1,nbvals(ptf)-1   ! nombre d'iso dans chaque interval 
        nn(j)=max(1,nint((nbiso(ptf))*denbas(j,ptf)))
        i=i+nn(j)
      enddo
      i=nbiso(ptf)-i !nombre d'iso perdues
2     continue
      if(i.ne.0)then
        do j=nbvals(ptf)-1,1,-1
          if(i.gt.0)then
            nn(j)=nn(j)+1
            i=i-1
          elseif(i.lt.0)then
            if(nn(j)-1.gt.0)then
              nn(j)=nn(j)-1
              i=i+1
            endif
          endif
        enddo
        goto 2
      endif
      nbciso(ptf)=1
      do k=1,3  ! couleur pour valeurs trop petites 
        c(k,1)=colbas(k,ncobas(1,1,ptf),ptf)
      enddo
      tviso(1,ptf)=-infini
      do j=1,nbvals(ptf)-1
        v1=valbas(j,ptf)
        v2=valbas(j+1,ptf)
        n=nn(j)
        rgbhsl=rvbiso(ptf)
        if(abs( colbas(1,ncobas(2,j,ptf),ptf)
     +         -colbas(2,ncobas(2,j,ptf),ptf)).le.eps
     +.and.abs( colbas(2,ncobas(2,j,ptf),ptf)
     +         -colbas(3,ncobas(2,j,ptf),ptf)).le.eps
     +.and.abs( colbas(3,ncobas(2,j,ptf),ptf)
     +         -colbas(1,ncobas(2,j,ptf),ptf)).le.eps
     +.or. abs( colbas(1,ncobas(1,j+1,ptf),ptf)
     +         -colbas(2,ncobas(1,j+1,ptf),ptf)).le.eps
     +.and.abs( colbas(2,ncobas(1,j+1,ptf),ptf)
     +         -colbas(3,ncobas(1,j+1,ptf),ptf)).le.eps
     +.and.abs( colbas(3,ncobas(1,j+1,ptf),ptf)
     +         -colbas(1,ncobas(1,j+1,ptf),ptf)).le.eps
     +  )then   ! c1 ou c2 sur droite des gris --> interpole en rgb
          rgbhsl=rvb
        endif
        if(rgbhsl.eq.hsl)then
          call rgbhsv(colbas(1,ncobas(2,j,ptf),ptf)
     +               ,colbas(2,ncobas(2,j,ptf),ptf)
     +               ,colbas(3,ncobas(2,j,ptf),ptf)
     +               ,c1(1),c1(2),c1(3))
          call rgbhsv(colbas(1,ncobas(1,j+1,ptf),ptf)
     +               ,colbas(2,ncobas(1,j+1,ptf),ptf)
     +               ,colbas(3,ncobas(1,j+1,ptf),ptf)
     +               ,c2(1),c2(2),c2(3))
          if(c2(1)-c1(1).ge.0.5)then  ! diff des teintes 
            c1(1)=c1(1)+1.
          elseif(c1(1)-c2(1).ge.0.5)then  ! diff des teintes 
            c2(1)=c2(1)+1.
          endif
        else
          do k=1,3
            c1(k)=colbas(k,ncobas(2,j,ptf),ptf)
            c2(k)=colbas(k,ncobas(1,j+1,ptf),ptf)
          enddo
        endif

        rr=raibas(j,ptf)
        dv=v2-v1
        do k=1,3
          dc(k)=c2(k)-c1(k)
        enddo
        vv=v1
        do k=1,3
          cc(k)=c1(k)
        enddo
        if(rr.eq.1.)then
          stepv=dv/n
        else
          stepv=dv*(rr-1.)/(rr**n-1.)
        endif
        do k=1,3
          stepc(k)=dc(k)/n
        enddo
        do i=0,n
          nbciso(ptf)=nbciso(ptf)+1
          if(rgbhsl.eq.hsl)then
            call hsvrgb(cc(1),cc(2),cc(3)
     +      ,c(1,nbciso(ptf)),c(2,nbciso(ptf)),c(3,nbciso(ptf)))
          else
            do k=1,3
              c(k,nbciso(ptf))=cc(k)
            enddo
          endif
          tviso(nbciso(ptf),ptf)=vv
          do k=1,3
            cc(k)=cc(k)+stepc(k) ! lineaire en couleur 
          enddo
          vv=vv+stepv
          stepv=stepv*rr  ! geometrique en valeur 
        enddo
cx        if(filiso(ptf).eq.remplies_iso.and.nbcolo.gt.8)then
cx          do i=nbciso(ptf)-n,nbciso(ptf)-1
cx            do k=1,3
cx              c(k,i)=0.5*(c(k,i)+c(k,i+1))
cx            enddo
cx          enddo
cx        endif
        if(j.ne.nbvals(ptf)-1)then
          if(ncobas(1,j+1,ptf).eq.ncobas(2,j+1,ptf))then
            nbciso(ptf)=nbciso(ptf)-1 !suprime la derniere couleur si la couleur avant et apres 
                          ! est la meme ; on ne suprime pas a la fin 
          endif
        endif
      enddo
      if(nbiso(ptf).eq.0)then
        nbciso(ptf)=nbciso(ptf)+1
      endif
      tviso(nbciso(ptf),ptf)=vmaso(ptf)
      do k=1,3  ! couleur pour valeurs trop grandes 
        c(k,nbciso(ptf))=colbas(k,ncobas(2,nbvals(ptf),ptf),ptf)
      enddo
      nbciso(ptf)=nbciso(ptf)+1
      tviso(nbciso(ptf),ptf)=infini
      do k=1,3  ! couleur pour valeurs trop grandes 
        c(k,nbciso(ptf))=colbas(k,ncobas(2,nbvals(ptf),ptf),ptf)
      enddo
      if(nbcolo.le.8)then
        do i=1,nbciso(ptf)
          tciso(i,ptf)=1
        enddo
      else
        do i=1,nbciso(ptf)  ! recherche l'indice des couleurs dans la table
          tciso(i,ptf)=zfndtc(c(1,i),c(2,i),c(3,i),r,v,b,nbcolo)
        enddo  
        do i=1,nbciso(ptf)-1   ! supression des legers depassements
          if(tviso(i,ptf).gt.tviso(i+1,ptf))then
            tviso(i+1,ptf)=tviso(i,ptf)
          endif
        enddo
      endif
      end
