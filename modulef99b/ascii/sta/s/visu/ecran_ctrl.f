      subroutine ecran_ctrl
c     mise a jour de l'ecran de control
      include 'td2d.ins'
      integer ptccod
      external ptccod,scal
c ======================================================================
      integer ptctrl,ptoc,pto,colfnd,coltxt,j
      real xyc(4),ff(4),msq(4)
      real  sx,sy,sz,dx,dy,dz,bbeta
      real extr(2,3)
      logical bbool


      if(infile.eq.oui)return
      call commen('ECRAN_CTRL')
      if(fmark.le.0)then
        call instxt(outfil,'ERREUR:ECRAN_CTRL: pas de fenetre marquee') #FR
c       call instxt(outfil,'ERREUR:ECRAN_CTRL: no marked window')       #GB
        call afftxt(outfil)
        call dring
        return
      endif
      ptctrl=ptccod('ecran_control')
      call clearf(ptctrl)
      call inqxbt(ptctrl,xyc) !extremas de l'ecran de control 
      call draw3(0)
      call  colbut(ptctrl,colfnd,coltxt)
      call ligh3(-1,-1,coltxt)
      call thick(0.1)
c     materialisation de la fenetre marquee dans l'ecran de control
      call qfen(f(1,fmark),xyc,ff)
      call fentr2(ff(1),ff(2),ff(3),ff(4))
      call clip(.true.)           ! Clipping 2d 
      call clip3(.true.,.true.)   ! Clippings 3d (cotes et profondeur ) 
c     recherche un objet dans la fenetre
      do j=1,3
        extr(1,j)= infini
        extr(2,j)=-infini
      enddo
      ptoc=ptocc(fmark)
      bbool=.false.
1     continue  ! recherche des extremas de la fenetre 
      if(ptoc.ne.0)then
        pto=ptobj(ptoc)   ! pointeur sur objet 
        if(typage(pto).eq.topologie)then
          do j=1,3
            extr(1,j)=min(extr(1,j),extrem(1,j,pto))
            extr(2,j)=max(extr(2,j),extrem(2,j,pto))
          enddo
          bbool=.true.
        endif
        ptoc=nxtocc(ptoc)
        goto 1
      endif
      if(.not.bbool)then
        call instxt(outfil,'ECRAN_CTRL: mauvais type de donnee')        #FR
c       call instxt(outfil,'ECRAN_CTRL: wrong data type')               #GB
        call afftxt(outfil)
        call dring
        return
      endif
      ptoc=ptocc(fmark)
      if(alpha(fmark).gt.0.)then  ! si perspective 
        if(ptoc.ne.0)then ! il existe un objet 
          bbeta=atan((f(4,fmark)-f(3,fmark))/(f(2,fmark)-f(1,fmark))
     +              *tan(alpha(fmark)))
        else
          bbeta=atan((xyc(4)-xyc(3))/(xyc(2)-xyc(1))*tan(alpha(fmark)))
        endif
        call nopers(.false.)      ! Demande perspective 
        call prspct(alpha(fmark),bbeta)       ! Angles de perspectives
      else ! projection orthogonale 
        bbeta=0.
        call nopers(.true.)      ! Demande  pas de perspective 
c       masque non deformant   msq
        call qmsq(masque(1,fmark),ff,msq)
        dx=0.5*(msq(2)-msq(1))
        dy=0.5*(msq(4)-msq(3))
        msq(1)=-dx
        msq(2)= dx
        msq(3)=-dy
        msq(4)= dy
        call masqu2(msq(1),msq(2),msq(3),msq(4))
      endif
      call push          ! Debut de transformation   
        call nrmlst(pobs(1,fmark),pobs(2,fmark),pobs(3,fmark)
     +           ,pvu(1,fmark), pvu(2,fmark), pvu(3,fmark),verti(fmark))
      call prepar                   ! Preparation a la visualisation   
        call drw3tx(0.5,0.,0) ! materialise le point vu 
        call txt3d('X',1,pvu(1,fmark),pvu(2,fmark),pvu(3,fmark))
        call push                ! debut de transformations 
          if(ptoc.ne.0)then   ! il existe un objet 
            sx=extr(2,1)-extr(1,1)
            sy=extr(2,2)-extr(1,2)
            sz=extr(2,3)-extr(1,3)
            dx=extr(1,1)
            dy=extr(1,2)
            dz=extr(1,3)
          else
            sx=pvu(1,fmark)-pobs(1,fmark)
            sy=pvu(2,fmark)-pobs(2,fmark)
            sz=pvu(3,fmark)-pobs(3,fmark)
            dx=pvu(1,fmark)
            dy=pvu(2,fmark)
            dz=pvu(3,fmark)
          endif
          call scal(sx,sy,sz)
          call trsl(dx,dy,dz)
        call prepar              ! preparation a visualisation 
cx          call draw3(1)          ! trace en traits pointilles
cx          call triedr            ! objet triedre 
          call ccube(fmark,0)    ! objet cube 
        call pull                ! fin de transformations 
      call pull                ! fin de transformations 
c     materialisation de la fenetre marquee dans l'ecran de control
      call qmsq(f(1,fmark),xyc,ff)
      call fentr2(xyc(1),xyc(2),xyc(3),xyc(4))
      call masqu2(ff(1),ff(2),ff(3),ff(4))
      call clip(.false.)
      call ligh3(-1,-1,coltxt)
      call thick(0.5)
      call draw3(0)          ! trace en traits plein 
      call mov2to(f(1,fmark),f(3,fmark))
      call lin2to(f(2,fmark),f(3,fmark))
      call lin2to(f(2,fmark),f(4,fmark))
      call lin2to(f(1,fmark),f(4,fmark))
      call lin2to(f(1,fmark),f(3,fmark))
      end
