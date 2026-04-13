      subroutine affcom(flag,adrc,ptf)
      integer adrc,flag,ptf
c     affiche le decoration de la fenetre ptf
c     si flag =0 on le trace avec la couleur du fond  ( effacement )
c     si flag =1 on le trace avec sa couleur
      include 'td2d.ins'
      external seg2d,polic1,polic2,polic3
c ======================================================================
      real dd(2),p1(2),p2(2),n1(2),n2(2),dc(3),ll(2),a,sina,cosa
      real x(2),y(2),p(3),dx,dy,bbeta,msq(4)
      integer colfnd,coltxt
       
      if(ptf.le.0)return
      if(adrc.le.0)return
      if(chcomm(adrc).eq.vide)return   ! decoration vide
      dd(1)=f(2,ptf)-f(1,ptf)
      dd(2)=f(4,ptf)-f(3,ptf)
      call colbut(ptecran,colfnd,coltxt)
      call fentr2(f(1,ptf),f(2,ptf),f(3,ptf),f(4,ptf))
      if(dimfen(ptf).eq.2)then
        call qmsq(masque(1,ptf),f(1,ptf),msq)
      else   ! 3d 
        if(alpha(ptf).gt.0.)then
          call nopers(.false.)          ! Demande perspective 
          dx=f(2,ptf)-f(1,ptf)
          dy=f(4,ptf)-f(3,ptf)
          bbeta=atan(dy/dx*tan(alpha(ptf)))
          masque(1,ptf)=-tan(alpha(ptf))
          masque(2,ptf)=tan(alpha(ptf))
          masque(3,ptf)=-tan(bbeta)
          masque(4,ptf)=tan(bbeta)
          call qmsq(masque(1,ptf),f(1,ptf),msq)
        else  ! projection orthogonale 
          call nopers(.true.)          ! Demande pas de perspective 
          call qmsq(masque(1,ptf),f(1,ptf),msq)  ! masque non deformant
          dx=0.5*(msq(2)-msq(1))
          dy=0.5*(msq(4)-msq(3))
          msq(1)=-dx
          msq(2)= dx
          msq(3)=-dy
          msq(4)= dy
          call masqu2(msq(1),msq(2),msq(3),msq(4))
        endif
      endif
      if(tccomm(0,adrc).eq.0)then  ! % fenetre
        p1(1)=f(1,ptf)+p1comm(1,adrc)*dd(1) !  en cm.
        p1(2)=f(3,ptf)+p1comm(2,adrc)*dd(2) !  en cm.
      else                         ! util
        if(dimfen(ptf).eq.2)then   ! util 2D
          p1(1)=f(1,ptf)+(p1comm(1,adrc)-msq(1))/(msq(2)-msq(1))*dd(1) !  en cm.
          p1(2)=f(3,ptf)+(p1comm(2,adrc)-msq(3))/(msq(4)-msq(3))*dd(2) !  en cm.
        else                       ! util 3D
          if(alpha(ptf).gt.0.)then
            call nopers(.false.)          ! Demande perspective 
            call prspct(alpha(ptf),bbeta) ! Angles de perspectives 
          else   ! projection orthogonale 
          endif
          call push                 ! Debut de transformation   
            call nrmlst(pobs(1,ptf),pobs(2,ptf),pobs(3,ptf)
     +            ,pvu(1,ptf), pvu(2,ptf), pvu(3,ptf),verti(ptf))
          call prepar               ! Preparation a la visualisation   
            call posit3(p1comm(1,adrc),p1comm(2,adrc),p1comm(3,adrc)
     +               ,p1(1),p1(2))  ! en cm.
          call pull
        endif
      endif
      if(tccomm(1,adrc).eq.0)then   ! % fenetre
        p2(1)=f(1,ptf)+p2comm(1,adrc)*dd(1) ! position du texte en cm.
        p2(2)=f(3,ptf)+p2comm(2,adrc)*dd(2)
      else                          ! util
        if(dimfen(ptf).eq.2)then    ! util 2D
          p2(1)=f(1,ptf)+(p2comm(1,adrc)-msq(1))/(msq(2)-msq(1))*dd(1)
          p2(2)=f(3,ptf)+(p2comm(2,adrc)-msq(3))/(msq(4)-msq(3))*dd(2)
        else                        ! util 3D 
          if(alpha(ptf).gt.0.)then
            call nopers(.false.)         ! Demande perspective 
            call prspct(alpha(ptf),bbeta) ! Angles de perspectives 
          else   ! projection orthogonale 
          endif
          call push                           ! Debut de transformation   
            call nrmlst(pobs(1,ptf),pobs(2,ptf),pobs(3,ptf)
     +            ,pvu(1,ptf), pvu(2,ptf), pvu(3,ptf),verti(ptf))
          call prepar                   ! Preparation a la visualisation   
            call posit3(p1comm(1,adrc),p1comm(2,adrc),p1comm(3,adrc)
     +               ,p2(1),p2(2))  ! en cm.
          call pull
        endif
      endif
      call masqu2(f(1,ptf),f(2,ptf),f(3,ptf),f(4,ptf))
      call thick(thcomm(adrc))
      call draw3(tycomm(adrc))
      call drw3tx(szcomm(adrc),2.*sscomm(adrc)/pi,0)
      call clip(.true.)
     
      if(flag.eq.0)then
        call ligh3(-1,-1,colfnd)
      else
        call setcol(cocomm(1,adrc),cocomm(2,adrc),cocomm(3,adrc))
      endif
      if(chcomm(adrc).eq.ctext)then     ! texte
        if(lcomm(adrc).le.0)return
        p(3)=0.
        dc(3)=0.
c        call ctrtxt(ctcomm(1,adrc),ctcomm(2,adrc))
        a=sscomm(adrc)
        cosa=cos(a)
        sina=sin(a)
        ll(1)=szcomm(adrc)*lcomm(adrc)
        ll(2)=szcomm(adrc)
        x(1)=p1(1)-ctcomm(1,adrc)*ll(1)*cosa+ctcomm(2,adrc)*ll(2)*sina
        y(1)=p1(2)-ctcomm(1,adrc)*ll(1)*sina-ctcomm(2,adrc)*ll(2)*cosa
        n1(1)=ll(1)*cosa
        n1(2)=ll(1)*sina
        n2(1)=-ll(2)*sina
        n2(2)=ll(2)*cosa
c        p(1)=x(1)+n2(1)/2.
c        p(2)=y(1)+n2(2)/2.
        p(1)=x(1)
        p(2)=y(1)
        dc(1)=n1(1)/lcomm(adrc)
        dc(2)=n1(2)/lcomm(adrc)
c        call ctrtxt(0.25,0.5)
       call commen('Debut decoration texte '//comm(adrc)(1:lcomm(adrc)))
        call strsft(comm(adrc)(1:lcomm(adrc)),lcomm(adrc),
     +  p,dc,dc,0.,0.7*szcomm(adrc),szcomm(adrc),seg2d,polic3)
        call commen('Fin decoration texte')
c        do i=1,lcomm(adrc)
c         call txt2d(comm(adrc)(i:i)//' ',2
c     +        ,p(1)+(2*i-1)*dc(1)/2.,p(2)+(2*i-1)*dc(2)/2.)
c        enddo
c        call txt2d('+',1,p1(1),p1(2))
      elseif(chcomm(adrc).eq.ctrait)then   ! trait
        call mov2to(p1(1),p1(2))
        call lin2to(p2(1),p2(2))
      elseif(chcomm(adrc).eq.ccad)then   ! cadre
        call commen('Debut decoration cadre')
        if(dimfen(ptf).eq.2)then    !  2D
          call mov2to(p1(1),p1(2))
          call lin2to(p2(1),p1(2))
          call lin2to(p2(1),p2(2))
          call lin2to(p1(1),p2(2))
          call lin2to(p1(1),p1(2))
        else                        !  3D
          if(tccomm(0,adrc).ne.0.and.tccomm(1,adrc).ne.0)then   ! % util
c           cadre completement en 3D
            call cubepp(p1comm(1,adrc),p2comm(1,adrc))
          else
            call mov2to(p1(1),p1(2))
            call lin2to(p2(1),p1(2))
            call lin2to(p2(1),p2(2))
            call lin2to(p1(1),p2(2))
            call lin2to(p1(1),p1(2))
          endif
        endif
        call commen('Fin decoration cadre')
      elseif(chcomm(adrc).eq.ciso)then   ! isoval
        call commen('Debut decoration isovaleurs')
        if(flag.eq.0)then
          call ligh3(-1,-1,colfnd)
          call debfac
            call drect2(p1(1),p1(2),p2(1)-p1(1),p2(2)-p1(2))
          call finfac
        else
          call degrad_iso(ptf,p1(1),p1(2),p2(1)-p1(1),p2(2)-p1(2)
     +                   ,.true., szcomm(adrc), thcomm(adrc))
        endif
        call commen('Fin decoration isovaleurs')
      elseif(chcomm(adrc).eq.caxe)then     ! axes
        call commen('Debut decoration axes')
        if(dimfen(ptf).eq.2)then    !  2D
          call draw_axes(ptf,adrc,p1,p2)
        else
          if(tccomm(0,adrc).ne.0.and.tccomm(1,adrc).ne.0)then   ! % util
            call draw_axes(ptf,adrc,p1comm(1,adrc),p2comm(1,adrc))
          else
            call draw_axes(ptf,adrc,p1,p2)
          endif
        endif
        call commen('Fin decoration axes')
      endif
      call clip(.false.)
      end
