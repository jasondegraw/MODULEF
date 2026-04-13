      subroutine ctrl_iso
c     trace les iso et leurs valeurs dans l'ecran des isovaleurs
      include 'td2d.ins'
      external ptccod,pticod
      integer ptccod,pticod
c ======================================================================
      integer i,k,pteiso
      real xyc(4),mxy(4),dx,xc,dv,vbmin,vbmax
      character*64 buf
      double precision depsp
      integer lbuf,colfnd,coltxt
      
      if(nbvals(fmark).eq.1)then
        nbiso(fmark)=0 ! une valeur --> 0 interval 
        call valcur(pticod(nb_isos),float(nbiso(fmark)))
      endif    
c     equilibrage des densites
      dv=0.
      do i=1,nbvals(fmark)-1
        if(denbas(i,fmark).ne.0.)then
          dv=dv+denbas(i,fmark)
        else
          denbas(i,fmark)=1.
          dv=dv+denbas(i,fmark)
        endif
      enddo
      do i=1,nbvals(fmark)-1
        denbas(i,fmark)=denbas(i,fmark)/dv
      enddo

      if(infile.eq.oui)then
        call qcoiso(fmark) !compile  table des numeros de couleurs et des valeurs 
        return
      endif
      pteiso=ptccod('ecran_iso')
      call inqxbt(pteiso,xyc) !extremas de l'ecran de control des iso 
      call  colbut(pteiso,colfnd,coltxt)
      call debfac(0)
        call drwrec(pteiso,colfnd)
      call finfac
      call thick(0.1)
      dx=vmaso(fmark)-vmiso(fmark)
      if(dx.eq.0.)dx=max(1.,abs(vmiso(fmark)))  ! cas d'une seule valeur 
      mxy(1)=vmiso(fmark)-(pmarg+marg)*dx
      mxy(2)=vmaso(fmark)+pmarg*dx
      mxy(3)=-2.
      mxy(4)=nbbase(fmark)+1
      call fentr2(xyc(1),xyc(2),xyc(3),xyc(4))
      call masqu2(mxy(1),mxy(2),mxy(3),mxy(4))
c     les axes
      call draw3(0)
      call thick(0.3)
      call ligh3(-1,-1,coltxt)
c      horizontale 
      call mov2to(vmiso(fmark)-(pmarg+marg)*dx,0.)
      call lin2of(dx+(2*pmarg+marg)*dx,0.)
      call ctrtxt(0.,0.5)
      call drw3tx(0.2,0.,0)
      call txt2d('Val',3,vmiso(fmark)-(pmarg+marg)*dx,-0.5)
c      horizontale separation val/raison
      call mov2to(vmiso(fmark)-(pmarg+marg)*dx,-1.)
      call lin2of(dx+(2.*pmarg+marg)*dx,0.)
      call txt2d('Rais',4,vmiso(fmark)-(pmarg+marg)*dx,-1.25)
c      horizontale separation raison/densite
      call mov2to(vmiso(fmark)-(pmarg+marg)*dx,-1.5)
      call lin2of(dx+(marg+2.*pmarg)*dx,0.)
      call txt2d('Dens',4,vmiso(fmark)-(pmarg+marg)*dx,-1.75)
c      verticale
      call mov2to(vmiso(fmark)-pmarg*dx,-2.)
      call lin2of(0.,float(nbbase(fmark)+3))
      call thick(0.01)
c     cases de couleurs a gauche
      xc=vmiso(fmark)-pmarg*dx-0.2*dx
      do i=1,nbbase(fmark)
        call setcol(colbas(1,i,fmark),colbas(2,i,fmark)
     +             ,colbas(3,i,fmark))
        call debfac(0)
          call drect2(xc,i-0.4,dx*dxcol,0.8)
        call finfac
        call ligh3(-1,-1,coltxt)
        call drect2(xc,i-0.4,dx*dxcol,0.8)
        call draw3(1)
c       horizontales
        call mov2to(vmiso(fmark)-pmarg*dx,float(i))
        call lin2to(vmaso(fmark),float(i))
        call draw3(0)
      enddo
c     courbe de reponse
      vbmin=valbas(1,fmark)
      vbmax=valbas(1,fmark)
      do i=2,nbvals(fmark)
        vbmin=min(vbmin,valbas(i,fmark))
        vbmax=max(vbmax,valbas(i,fmark))
      enddo
      depsp=1.D-3
      if(max(abs(vbmax),abs(vbmin)).gt.0.)then
        depsp= 1.D-3*(vbmax-vbmin)/max(abs(vbmax),abs(vbmin))
      endif
      if(depsp.eq.0.)depsp=1.d-9
      do i=1,nbvals(fmark) 
        call encod(dble(valbas(i,fmark)),depsp,buf,lbuf)
        call ctrtxt(0.5,1.1+1.1*mod(i,2))
        call txt2d(buf,lbuf,valbas(i,fmark),-0.3)
        call thick(0.3)
c       courbe de reponse
        if(filiso(fmark).eq.traits_iso.or.nbcolo.le.8
     +  .or.sviso(fmark).eq.volumes_iso)then
           k=1 ! on fait comme si la courbe etait continue ( valeur avant) 
        else
           k=2 ! courbe non continue 
        endif
        if(i.eq.1)then   ! avant vmin
          call mov2to(vmiso(fmark)-pmarg*dx,float(ncobas(1,i,fmark)))
          call lin2to(valbas(i,fmark),float(ncobas(1,i,fmark)))
        endif
        if(i.lt.nbvals(fmark))then
          call mov2to(valbas(i,fmark),float(ncobas(k,i,fmark)))
          call lin2to(valbas(i+1,fmark),float(ncobas(1,i+1,fmark)))
        else   ! apres vmax
          call mov2to(valbas(i,fmark),float(ncobas(k,i,fmark)))
          call lin2to(vmaso(fmark)+pmarg*dx,float(ncobas(k,i,fmark)))
        endif
        call ctrtxt(0.,0.)
        call txt2d('X',1,valbas(i,fmark),float(ncobas(1,i,fmark)))  ! marques sur les segments 
        call txt2d('X',1,valbas(i,fmark),float(ncobas(k,i,fmark)))  ! marques sur les segments 
        call txt2d('X',1,valbas(i,fmark),0.)  ! marques sur l'axes des valeurs
        call thick(0.01)
        call draw3(1)
c       verticale
        call mov2to(valbas(i,fmark),-2.)
        call lin2of(0.,nbbase(fmark)+2.)
        call draw3(0)
      enddo
      call ctrtxt(0.5,0.5)
      do i=1,nbvals(fmark)-1 ! trace des densites et des raisons 
        call encod(dble(raibas(i,fmark)),1.D-2,buf,lbuf)
      call txt2d(buf,lbuf,0.5*(valbas(i,fmark)+valbas(i+1,fmark)),-1.25)
        call encod(100.D0*denbas(i,fmark),1.D0,buf,lbuf)
      call txt2d(buf,lbuf,0.5*(valbas(i,fmark)+valbas(i+1,fmark)),-1.75)
      enddo
      call ctrtxt(0.,0.)
      call qcoiso(fmark) !compile  table des numeros de couleurs et des valeurs 
c     trace le degrade des iso
      call degrad_iso(fmark, vmiso(fmark)-pmarg*dx*0.5,nbbase(fmark)+0.25
     +                    ,dx*(1.+pmarg), 0.5, .false., -1., -1.)
      end
