      subroutine draw_axes(ptf,adrc,p1,p2)
      integer ptf,adrc   
      real p1(3),p2(3) 
c     trace la decoration AXE adrc de la fenetre ptf
c     p1 et p2 coordonnees en cm. ou utilisateur
      include 'td2d.ins'
      external stereo
      integer stereo
      integer segg,polic3
      external segg,polic3
c=============================================================================
      real bbeta, msq(4), dd, ecart, extr(2,3),pp1(2),pp2(2),ddd(2)
      integer i,j,k, lbuf, ptoc, pto
      real  angshr, largg, hautt
      real delta(3,3),h(3),d(3),pos(3),centra(2,3)
      double precision depsp
      integer nbgrad(3),nbval(3)
      character*64 buf
c      logical inv(3)
      character*3 ax
      integer next3(3),next2(2)
      common/boite/xmin,xmax,ymin,ymax,zmin,zmax
      real xmin,xmax,ymin,ymax,zmin,zmax,rr
      common/boitet/x1,x2,y1,y2,z1,z2
      real x1,x2,y1,y2,z1,z2
      common/zaxyz/nbax,ip1(10),ip2(10),val1(10),val2(10),iec(10),
     1iref(10),modg(10),ngrad(10),nsub(10),xint(10),nf(10),xhx(10),
     2xhy(10),xtir(10),xep(10),kl(10),ipla(10),direc(10,3)
      integer nbax,ip1,ip2,iec,iref,modg,ngrad,nsub,nf,kl,ipla
      real val1,val2,xint,xhx,xhy,xtir,xep,direc
      common/zzdefa/is(2,6),iz(6),isig(6),ipos(6),iaxe(6)
      integer is,iz,isig,ipos,iaxe
      common/z1alax/kaxes,nbaxes
      integer kaxes,nbaxes
      common/z2alax/ivax,rax,vax,bax
      integer ivax
      real rax,vax,bax
      common/typoli/ipol
      integer ipol
      common/zllegz/lkl(3)
      integer lkl
      common/ax3d/imodax,igr
      integer imodax,igr
      real obsph(3)
      data ax/'XYZ'/
      data next3/2,3,1/
      data next2/2,1/
      data centra/0.5,1.5, 1.2,0.0, 0.5,-0.5/
        
c      print*,'DRAW_AXES en cours d''implementation.... '
c      print*,' p1=',p1,' p2=',p2,'    en cm.'
      call clip(.false.)
      call rect(f(1,ptf),f(3,ptf),f(2,ptf),f(4,ptf))
      call fentr2(f(1,ptf),f(2,ptf),f(3,ptf),f(4,ptf))
      bbeta=atan((f(4,ptf)-f(3,ptf))/(f(2,ptf)-f(1,ptf))
     +                 *tan(alpha(ptf)))

      nbgrad(1)=50   ! nombre de graduations sur les axes 
      nbgrad(2)=20   ! nombre de graduations sur les axes 
      nbgrad(3)=10   ! nombre de graduations sur les axes 
      nbval(1)=5     ! nombre de valeurs affichees sur les axes 
      nbval(2)=5     ! nombre de valeurs affichees sur les axes 
      nbval(3)=5     ! nombre de valeurs affichees sur les axes 
c      inv(1)=.true.
c      inv(2)=.false.
c      inv(3)=.false.
      call clip(.true.)             ! Clipping 2d 
      call clip3(.true.,.true.)     ! Clippings 3d (cotes et profondeur ) 
      if(dimfen(ptf).eq.3)then
c     ========================
        if(alpha(ptf).gt.0.)then
          call nopers(.false.)            ! Demande perspective 
          call prspct(alpha(ptf),bbeta)   ! Angles de perspectives 
        else
          call nopers(.true.)          ! Demande pas de perspective  
c         masque non deformant  msq
          call qmsq(masque(1,ptf),f(1,ptf),msq)
          d(1)=0.5*(msq(2)-msq(1))
          d(2)=0.5*(msq(4)-msq(3))
          call masqu2(-d(1),d(1),-d(2),d(2))
        endif
        if(stere.and.alpha(ptf).gt.0.)then
          dd=0.
          do i=1,3
            dd=dd+(pobs(i,ptf)-pvu(i,ptf))**2
          enddo
          dd=sqrt(dd)
          ecart=dd*tan(alpha(ptf)/20.)
          i=stereo(stere,ecart)
          call setcol(1.,1.,1.)
        else
          ecart=1.
          i=stereo(stere,ecart)
        endif
c       recherche des extrema a afficher          
        do i=1,3
          extr(1,i)=infini
          extr(2,i)=-infini
        enddo
        ptoc=ptocc(ptf)    ! pointeur sur occurence 
3       continue           ! pour tous les objets de la fenetre 
        if(ptoc.gt.0)then
          pto=ptobj(ptoc)
          do i=1,3
            extr(1,i)=min(extr(1,i),extrem(1,i,pto))
            extr(2,i)=max(extr(2,i),extrem(2,i,pto))
          enddo
          ptoc=nxtocc(ptoc)
          goto 3
        endif
        rr=(extr(2,1)-extr(1,1))**2
     +    +(extr(2,2)-extr(1,2))**2
     +    +(extr(2,3)-extr(1,3))**2
        rr=0.5*sqrt(rr)
        masque(5,fmark)=rr/16384.   ! zmin
        masque(6,fmark)=1.e+16   ! zmax
cx        call masqu3(masque(5,ptf),masque(6,ptf))
        if(tccomm(0,adrc).ne.0.and.tccomm(1,adrc).ne.0)then   ! % util
c          print*,'DRAW_AXES:axes completement en 3D',p1,p2
          x1=p1(1)  ! boite geometrique
          y1=p1(2)
          z1=p1(3)
          x2=p2(1)
          y2=p2(2)
          z2=p2(3)
        else
          x1=extr(1,1)   ! boite geometrique
          y1=extr(1,2)
          z1=extr(1,3)
          x2=extr(2,1)
          y2=extr(2,2)
          z2=extr(2,3)
        endif
        if(gdcomm(1,1,adrc).gt.gdcomm(2,1,adrc))then
          xmin=x1   ! boite graduations= boite geometrique
          ymin=y1
          zmin=z1
          xmax=x2
          ymax=y2
          zmax=z2
        else
          xmin=gdcomm(1,1,adrc)   ! boite graduations
          ymin=gdcomm(1,2,adrc)
          zmin=gdcomm(1,3,adrc)
          xmax=gdcomm(2,1,adrc)
          ymax=gdcomm(2,2,adrc)
          zmax=gdcomm(2,3,adrc)
        endif
        call inqcol(rax,vax,bax)
        call inqnco(ivax)
        ipol=3
        lkl(1)=0
        lkl(2)=0
        lkl(3)=0
        nbaxes=0
        kaxes=1
        imodax=2
        call knaxin
        if(verti(ptf).eq.3)then ! axe OZ
          call carsph(pobs(1,ptf),pvu(1,ptf),obsph,verti(ptf))
        elseif(verti(ptf).eq.1)then ! axe OX
          call carsph(pobs(1,ptf),pvu(1,ptf),obsph,verti(ptf))
        elseif(verti(ptf).eq.2)then ! axe OY
          call carsph(pobs(1,ptf),pvu(1,ptf),obsph,verti(ptf))
        endif
        call defaxe(obsph(1),obsph(2),is,iz,isig,ipos,iaxe)
        call conax3(6)
cc        call aj_grad(0)  ! le bord le plus petit est pris comme reference 
        call push                           ! Debut de transformation   
        call nrmlst(pobs(1,ptf),pobs(2,ptf),pobs(3,ptf)
     +            ,pvu(1,ptf), pvu(2,ptf), pvu(3,ptf),verti(ptf))
        call prepar                   ! Preparation a la visualisation   
          call txyz3d_a(2,0)
cy          do j=1,3
cy            do i=1,3
cy              if(i.eq.j)then
cy                delta(i,i)=extr(2,i)-extr(1,i)
cy              else
cy                delta(i,j)=0.
cy              endif
cy            enddo
cy          enddo
cy          angshr=0.
cy          hautt=min(delta(1,1)/nbgrad(1)
cy     +             ,delta(2,2)/nbgrad(2)
cy     +             ,delta(3,3)/nbgrad(3)) ! hauteur du texte soft
cy          largg=hautt*0.8  ! largeur du texte soft
cy          call drw3tx(0.5, 0., 0)
cy          do k=1,3  ! pour les 3 axes 
cy            buf=ax(k:k) // '='
cy            call encod(dble(extr(2,k)),0.001D0*delta(k,k),buf(3:),lbuf)
cy            call ctrtxt(centra(1,k),centra(2,k))
cy            do i=1,3
cy              pos(i)=extr(1,i)
cy              h(i)=0.
cy            enddo
cy            if(k.ne.verti(ptf))then
cy              h(verti(ptf))=min(delta(1,1),delta(2,2),delta(3,3))/20.  ! hauteur des graduations
cy            else
cy              h(mod(k+1,3)+1)=min(delta(1,1),delta(2,2),delta(3,3))/20.  ! hauteur des graduations
cy            endif
cy            call mov3to(extr(1,1),extr(1,2),extr(1,3))
cy            call lin3of(delta(1,k),delta(2,k),delta(3,k))
cy            call txt3d(buf,lbuf+2,extr(1,1)+delta(1,k)
cy     +                           ,extr(1,2)+delta(2,k)
cy     +                           ,extr(1,3)+delta(3,k))
cy            do i=1,3
cy              d(i)=delta(i,i)/nbgrad(i) ! ecart entre chaque graduation 
cy            enddo
cy            print*,'k=',k,' h=',h,' d=',d,' delta=',delta(k,k)
cyc           trace des graduations
cy            do i=1,nbgrad(k)
cy              pos(k)=pos(k)+d(k)  ! position de la graduation 
cy              call mov3to(pos(1), pos(2), pos(3))
cy              if(mod(i-1,nbval(k)).eq.0)then
cy                call lin3of(2.*h(1), 2.*h(2), 2.*h(3))  ! grande graduation avec la cote
cy              else
cy                call lin3of(h(1), h(2), h(3))   ! petite graduation 
cy              endif
cy            enddo
cyc           trace des valeurs            
cy            do i=1,3
cy              orig(i)=0.
cy              pos(i)=0.
cy              d(i)=0.
cy            enddo
cy            d(1)=delta(k,k)/nbgrad(k) ! ecart entre chaque graduation 
cy            call push 
cy             call rotaxe(0., 0., 0., 1., 1., 1., (k-1)*2.*pi/3.)
cy             call trsl(extr(1,1), extr(1,2), extr(1,3))
cy            call prepar
cy            do i=1,nbgrad(k)
cy              pos(1)=pos(1)+d(1)
cy              do j=1,3
cy                orig(j)=pos(j)
cy                if(inv(k))then
cy                  dir(j)=-d(j)
cy                else
cy                  dir(j)=d(j)
cy                endif
cy                dirl(j)=dir(j)
cy              enddo
cy              orig(2)=orig(2) + 3.*h(verti(ptf))
cy              if(mod(i-1,nbval(k)).eq.0)then
cy                call encod(dble(extr(1,k)+pos(1)), 0.001D0*delta(k,k), buf,lbuf)
cy                call strsft(buf, lbuf, orig, d, d, angshr, largg, hautt,
cy     +                   segg, polic3)
cy              endif
cy            enddo
cy            call pull
cy          enddo
        call pull
      else   ! 2D 
c     =============
c       masque non deformant
        call qmsq(masque(1,ptf),f(1,ptf),msq)
        call masqu2(msq(1),msq(2),msq(3),msq(4))
        pp1(1)=p1(1)
        pp1(2)=p1(2)
        pp2(1)=p2(1)
        pp2(2)=p2(2)
        if(p1(1).eq.p2(1).and.p1(2).eq.p2(2))then
c         recherche des extrema a afficher on met les axes sur les extrema
          do i=1,2
            extr(1,i)=infini
            extr(2,i)=-infini
          enddo
          ptoc=ptocc(ptf)    ! pointeur sur occurence 
33        continue           ! pour tous les objets de la fenetre 
          if(ptoc.gt.0)then
            pto=ptobj(ptoc)
            do i=1,2
              extr(1,i)=min(extr(1,i),extrem(1,i,pto))
              extr(2,i)=max(extr(2,i),extrem(2,i,pto))
            enddo
            ptoc=nxtocc(ptoc)
            goto 33
          endif
          do i=1,2
            pp1(i)=extr(1,i)
            pp2(i)=extr(2,i)
          enddo
          ddd(1)=f(2,ptf)-f(1,ptf)
          ddd(2)=f(4,ptf)-f(3,ptf)
          pp1(1)=f(1,ptf)+(pp1(1)-msq(1))/(msq(2)-msq(1))*ddd(1)
          pp1(2)=f(3,ptf)+(pp1(2)-msq(3))/(msq(4)-msq(3))*ddd(2)
          pp2(1)=f(1,ptf)+(pp2(1)-msq(1))/(msq(2)-msq(1))*ddd(1)
          pp2(2)=f(3,ptf)+(pp2(2)-msq(3))/(msq(4)-msq(3))*ddd(2)
        endif
        nbgrad(1)=25   ! nombre de graduations sur les axes 
        nbgrad(2)=25   ! nombre de graduations sur les axes 
c        print*,'p1comm=',p1comm(1,adrc),p1comm(2,adrc),'     en cm.'
c        print*,'p2comm=',p2comm(1,adrc),p2comm(2,adrc),'     en cm.'
        pp1(1)=(pp1(1)-f(1,ptf))/(f(2,ptf)-f(1,ptf))   ! en %
        pp2(1)=(pp2(1)-f(1,ptf))/(f(2,ptf)-f(1,ptf))
        pp1(2)=(pp1(2)-f(3,ptf))/(f(4,ptf)-f(3,ptf))   ! en %
        pp2(2)=(pp2(2)-f(3,ptf))/(f(4,ptf)-f(3,ptf))
        do k=1,2
           extr(1,k)=pp1(k)*(msq(2*k)-msq(2*k-1))+msq(2*k-1)
           extr(2,k)=pp2(k)*(msq(2*k)-msq(2*k-1))+msq(2*k-1)
c           print*,'extr=',extr(1,k),extr(2,k),'     en u.e.'
        enddo
        do j=1,2
          do i=1,2
            if(i.eq.j)then
              delta(i,i)=extr(2,i)-extr(1,i)
            else
              delta(i,j)=0.
            endif
          enddo
        enddo
        angshr=0.
        do k=1,2 ! pour les 2 axes 
c          hautt=abs(p2(k)-p1(k))/nbgrad(k)
c          hautt=min(max(hautt,0.25),0.55)
c         on interprete la taille
          hautt=szcomm(adrc) 
          largg=hautt*0.8
          call drw3tx(hautt,0.,0)
          if(k.eq.1)then
            pos(1)=extr(1,1)
            pos(2)=extr(1,2)+(extr(2,2)-extr(1,2))*ctcomm(2,adrc)
          else
            pos(1)=extr(1,1)+(extr(2,1)-extr(1,1))*ctcomm(1,adrc)
            pos(2)=extr(1,2)
          endif
          call mov2to(pos(1),pos(2))
          call lin2of(delta(1,k),delta(2,k))
          buf=ax(k:k)
          depsp= 1.D-3*(extr(2,k)-extr(1,k))/
     +          (max(abs(extr(2,k)),abs(extr(1,k))))
          call encod(dble(extr(2,k)),depsp,buf(3:),lbuf)
          call ctrtxt(centra(1,k),centra(2,k))
          call txt2d(buf,lbuf+2,pos(1)+2*delta(1,k)
     +                         ,pos(2)+2*delta(2,k))
c         trace des graduations
          do i=1,2
            h(i)=0.
            d(i)=0.
          enddo
          h(next2(k))=(extr(2,k)-extr(1,k))/50.  ! hauteur des graduations
          d(k)=delta(k,k)/nbgrad(k) ! ecart entre chaque graduation 
          do i=0,nbgrad(k)
            call mov2to(pos(1),pos(2))
            if(mod(i,nbgrad(k)/nbval(k)).eq.0)then
              call lin2of(2.*h(1), 2.*h(2))
              call encod(dble(pos(k)),1.D-1,buf,lbuf)
              call ctrtxt(centra(1,k),centra(2,k))
              call txt2d(buf,lbuf,pos(1),pos(2))
cx              call strsft(buf,lbuf,pos,d,d,angshr,largg,hautt
cx     +                     ,segg,polic3)
            else
              call lin2of(h(1), h(2))
            endif
            do j=1,2
              pos(j)=pos(j)+d(j)
            enddo
          enddo
        enddo
      endif
      call ctrtxt(0.,0.)
      end
