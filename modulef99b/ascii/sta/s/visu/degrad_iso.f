      subroutine degrad_iso(adrf,x,y,ddx,ddy,num,taille,epais)
      integer adrf
      logical num
      real x,y,ddx,ddy,taille,epais
      include'td2d.ins'
c     affiche dans le rectangle x,y,ddx,ddy le degrade des isovaleurs
c     de la fenetre adrf
c     si num on affiche aussi les valeurs avec:
c           une taille 'taille'   si elle >0
c           une epaisseur 'epais' si elle >0
c ======================================================================
      real dx,ax,bx,deltax,xmin,x1,dx1,y1,dy1,vbmin,vbmax,hhaut,thk
      double precision depsp
      integer i,j,lbuf,colfnd,coltxt
      character*64 buf
      external longg
      integer longg
      real propy
      parameter(propy=0.7) ! proportion des valeurs/degrade 
      
      if(epais .gt. 0.)then
        call thick(epais)
      else
        call thick(0.01)
      endif
      call  colbut(ptecran,colfnd,coltxt)
      call ligh3(-1,-1,coltxt)
      if(itrsdb(1,adrf).ne.isovaleurs)then
c       rectangle entourant le degrade
        call drect2(x,y,ddx,ddy)
        return
      endif
      dx=vmaso(adrf)-vmiso(adrf)
      if(dx.eq.0.)dx=max(1.,abs(vmiso(adrf)))    ! cas d'une seule valeur 
      deltax=dx*(1.+pmarg)
      xmin=vmiso(adrf)-pmarg*dx*0.5
c      xmax=vmaso(adrf)+pmarg*dx*0.5
      ax=ddx/deltax  ! coefs pour arriver dans le rectangle x,y,ddx,ddy 
      bx=x-ax*xmin
      if(num)then
        y1=y+propy*ddy
        dy1=(1.-propy)*ddy
      else
        y1=y
        dy1=ddy
      endif
c     taille des textes
      if(taille.gt.0.)then  
        hhaut=taille
      else
        hhaut=min(0.6,propy*ddy*0.2)
      endif
c     bande de degrade de couleurs
      do i=1,nbciso(adrf) 
        call ligh3(-1,-1,tciso(i,adrf))
        if(filiso(adrf).eq.traits_iso.or.nbcolo.le.8
     +  .or.sviso(adrf).eq.volumes_iso)then
          if(i.eq.1)then ! valeurs inferieurs (-infini)
            x1=x
          elseif(i.eq.nbciso(adrf))then ! valeurs superieurs (infini) 
            x1=x+ddx
          else
            x1=ax*tviso(i,adrf)+bx
            if(nbcolo.gt.8)then
              call draw3(0)
            else
              call draw3(mod(i,4))
            endif
            call mov2to(x1,y1)
            call lin2of(0.,dy1)
            call draw3(0)
          endif
        elseif(filiso(adrf).eq.remplies_iso)then
          call debfac(0)
          if(i.eq.1)then ! valeurs inferieurs (-infini)
            x1=x
            dx1=ax*pmarg*dx*0.5
          elseif(i.eq.nbciso(adrf)-1)then ! derniere valeur (vmaso) 
            if(nbciso(adrf).gt.3)then    ! car sinon: tviso(i-1)= -infini 
              x1=ax*vmaso(adrf)+bx
              dx1=ax*(tviso(i,adrf)-tviso(i-1,adrf))
            endif
          elseif(i.eq.nbciso(adrf))then ! valeurs superieurs (infini) 
            x1=ax*vmaso(adrf)+bx
            dx1=ax*pmarg*dx*0.5
          else
            x1=ax*tviso(i,adrf)+bx
            dx1=ax*(tviso(i+1,adrf)-tviso(i,adrf))
          endif
          call drect2(x1,y1,dx1,dy1)
          call finfac
        endif
        if(num.and.(filiso(adrf).eq.traits_iso.or.nbcolo.le.8
     +  .or.sviso(adrf).eq.volumes_iso))then
          do j=1,nbvals(adrf)  ! numeros des iso aux bases
            if(tviso(i,adrf).eq.valbas(j,adrf))then  ! si valeur de l'iso = valeur a une base
              call ligh3(-1,-1,coltxt)
              call drw3tx(hhaut,0.,0)
              call ctrtxt(0.5,0.5)
              write(buf,'(i4)')i-1
              lbuf=longg(buf)
              x1=ax*tviso(i,adrf)+bx
              call txt2d(buf,lbuf,x1,y1+dy1/2.)
            endif
          enddo
        endif
      enddo
      if(num)then
        call ligh3(-1,-1,coltxt)
c       valeurs
        call drw3tx(hhaut,0.,0)
        vbmin=valbas(1,adrf)
        vbmax=valbas(1,adrf)
        do i=2,nbvals(adrf)
          vbmin=min(vbmin,valbas(i,adrf))
          vbmax=max(vbmax,valbas(i,adrf))
        enddo
        depsp=1.D-3
        if(max(abs(vbmax),abs(vbmin)).gt.0.)then
          depsp= 1.D-3*(vbmax-vbmin)/max(abs(vbmax),abs(vbmin))
        endif
        if(depsp.eq.0.)depsp=1.d-9
        do i=1,nbvals(adrf)
          call encod(dble(valbas(i,adrf)),depsp,buf,lbuf)
          call ctrtxt(0.5,float(mod(i,2)))
          call txt2d(buf,lbuf,ax*valbas(i,adrf)+bx,y+propy*ddy*0.5)
          call mov2to(ax*valbas(i,adrf)+bx,y+propy*ddy)
          call lin2of(0.,-propy*ddy*0.3)
        enddo
c       rectangle entourant le degrade
        call drect2(x,y,ddx,ddy)
      endif
      end
