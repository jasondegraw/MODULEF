      subroutine noeud2(adress,mode)
      integer adress,mode
c
c     trace les noeud2 et les refs de l'element  bd(adress)
c      mode=-1 fond
c      mode=0 normal
c      mode=1 hight light
c
 
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
 
      real dx,dy,dalpha,xc(0:mxnode),yc(0:mxnode)
      real cosa,sina,alpha,theta
      integer i,j,j0,j1,j2,nunur
      integer ptt
      character*8 buf
c     lontxt= taille caractere en unitees utilisateur
      real lontxt
c     sixtxt= taille caracteres en c.m.
      real siztxt
      parameter(siztxt=0.21)
 
c     (1)=debut, (2)=milieu, (3)=fin
c     (vx,vy)=vecteur normal de decalage/(genx,geny) en cas de fissure
c     (vvx,vvy)=vecteur  de decalage a gauche et a droit
c               / (genx,geny) en cas de fissure
      real xgen(3),ygen(3),vx(3),vy(3)
      real vvx(gauche:droit,3),vvy(gauche:droit,3),l,r,modulv
 
      external cou1rf
      integer  cou1rf
c --    modif f.hecht mars 89  option de tracer softcp 
      if(appli.eq.apli3.and.optdrw.eq.1) return
      if(nbnode(adress).gt.0) then
       call gnin(bd(0,adress),xc(1),yc(1),nbnode(adress),raison(adress))
      endif
 
      do 2 i=1,3
        vx(i)=0.
        vy(i)=1.
2     continue
      lontxt=siztxt*(masque(2)-masque(1))/(fentre(2)-fentre(1))
c     longueur du tirete en cas de fissure (3 caracteres)
      modulv=lontxt*2.
      call drw3tx(siztxt,0.,0)
 
      if(bd(0,adress).eq.point)then
 
        xgen(2) = bd(1,adress)
        ygen(2) = bd(2,adress)
 
      elseif(bd(0,adress).eq.segmen)then
 
        xgen(1)=bd(1,adress)
        ygen(1)=bd(2,adress)
        xgen(2)=(bd(1,adress)+bd(3,adress))/2.
        ygen(2)=(bd(2,adress)+bd(4,adress))/2.
        xgen(3)=bd(3,adress)
        ygen(3)=bd(4,adress)
          l=sqrt((bd(3,adress)-bd(1,adress))**2
     +          +(bd(4,adress)-bd(2,adress))**2)
          if(l.le.eps)l=1.
          vx(1)= (bd(4,adress)-bd(2,adress))/l*modulv
          vy(1)=-(bd(3,adress)-bd(1,adress))/l*modulv
          vx(2)=vx(1)
          vy(2)=vy(1)
          vx(3)=vx(1)
          vy(3)=vy(1)
 
      elseif(bd(0,adress).eq.arc)then
 
        dx=bd(3,adress)-bd(1,adress)
        dy=bd(4,adress)-bd(2,adress)
 
        xgen(1)=bd(3,adress)
        ygen(1)=bd(4,adress)
        dalpha=bd(5,adress)/2.
        xgen(2)=bd(1,adress)+dx*cos(dalpha)-dy*sin(dalpha)
        ygen(2)=bd(2,adress)+dx*sin(dalpha)+dy*cos(dalpha)
        dalpha=bd(5,adress)
        xgen(3)=bd(1,adress)+dx*cos(dalpha)-dy*sin(dalpha)
        ygen(3)=bd(2,adress)+dx*sin(dalpha)+dy*cos(dalpha)
        r=sqrt((bd(3,adress)-bd(1,adress))**2
     +          +(bd(4,adress)-bd(2,adress))**2)/modulv
        if(r.le.eps)r=1.
        vx(1)=(xgen(1)-bd(1,adress))/r
        vy(1)=(ygen(1)-bd(2,adress))/r
        vx(2)=(xgen(2)-bd(1,adress))/r
        vy(2)=(ygen(2)-bd(2,adress))/r
        vx(3)=(xgen(3)-bd(1,adress))/r
        vy(3)=(ygen(3)-bd(2,adress))/r
 
      elseif(bd(0,adress).eq.spline)then
 
c       calcul du point visualisation du numero de ref
c       de l'element
 
cx        n=bd(1,adress)
        ptt=bd(2,adress)
        xc(0)=bd(1,car(ptt))
        yc(0)=bd(2,car(ptt))
        xc(nbnode(adress)-1)=bd(1,car(last(ptt)))
        yc(nbnode(adress)-1)=bd(2,car(last(ptt)))
        xgen(1)=xc(0)
        ygen(1)=yc(0)
        xgen(2)=xc((nbnode(adress)-1)/2)
        ygen(2)=yc((nbnode(adress)-1)/2)
        xgen(3)=xc(nbnode(adress)-1)
        ygen(3)=yc(nbnode(adress)-1)
        vx(1)= (yc(1)-yc(0))
        vy(1)=-(xc(1)-xc(0))
        j1=nbnode(adress)-1
        j0=max(j1/2-1,0)
        j2=min(j1/2+1,j1)
        vx(2)=-(yc(j0)-yc(j2))
        vy(2)= (xc(j0)-xc(j2))
        vx(3)= (yc(j1)-yc(j1-1))
        vy(3)=-(xc(j1)-xc(j1-1))
      else
 
        return
 
      endif
      do 10 i=1,3
        l = sqrt (vx(i)**2+vy(i)**2)/modulv
        if(l.gt.eps) then
          vx(i)=vx(i)/l
          vy(i)=vy(i)/l
        else
          vx(i)=0
          vy(i)=modulv
        endif
10    continue
c     calcul de vvx et vvy
      if(fissur(adress))then
       alpha=pi/3.
       cosa=cos(alpha)
       sina=sin(alpha)
       vvx(droit ,1)= vx(1)*cosa-vy(1)*sina
       vvy(droit ,1)= vx(1)*sina+vy(1)*cosa
       vvx(gauche,1)=-vx(1)*cosa-vy(1)*sina
       vvy(gauche,1)= vx(1)*sina-vy(1)*cosa
       vvx(droit ,2)=vx(2)
       vvy(droit ,2)=vy(2)
       vvx(gauche,2)=-vx(2)
       vvy(gauche,2)=-vy(2)
       vvx(droit ,3)= vx(3)*cosa+vy(3)*sina
       vvy(droit ,3)=-vx(3)*sina+vy(3)*cosa
       vvx(gauche,3)=-vx(3)*cosa+vy(3)*sina
       vvy(gauche,3)=-vx(3)*sina-vy(3)*cosa
      else
       do 20 i=gauche,droit
        do 20 j=1,3
         vvx(i,j)=0
         vvy(i,j)=0
20     continue
      endif
      call thick(mince)
      call draw3(0)
c     calcul du sens de l'ecriture
      theta = mod( 1.5 * pi + atan2(vy(2),vx(2)) ,pi )*2./pi
      if(theta.gt.1.) theta = theta - 2.
      call drw3tx(siztxt,theta,0)
 
c     visualisation du numero de ref de l'element en  xgen(2),ygen(2)
c                      =============
      if(fissur(adress))then
        j1=droit
      else
        j1=gauche
      endif
      do 6 j=gauche,j1
        if(nuref(j,adress).gt.0)then
          if(mode.eq.0.or.mode.eq.1)then
            call ligh3(-1,-1,cou1rf(nuref(j,adress)))
          else
            call ligh3(-1,-1,fond)
          endif
          call strint(nuref(j,adress),buf,i)
          if(fissur(adress))then
            call draw3(1)
            call thick(mince)
            call mov2to(xgen(2),ygen(2))
            call lin2of(vvx(j,2)*.666,vvy(j,2)*.666)
c           texte centre
            call ctrtxt(0.5,0.5)
          else
c           texte centre en bas
            call ctrtxt(0.5,-0.2)
          endif
          call txt2d( '[' // buf(1:i) // ']',i+2
     +        ,xgen(2)+vvx(j,2),ygen(2)+vvy(j,2))
        endif
6     continue
 
      call ctrtxt(0.,0.)
      if(bd(0,adress).eq.point.or.appli.eq.apli3) return
c     ++++++++++++++++++++++++++++++++++++++++++  ----->
 
c      visualisation des noeuds
c      =========================
 
        if(mode.eq.0.or.mode.eq.1)then
          call ligh3(-1,-1,cou1rf(nuref(gauche,adress)))
        else
          call ligh3(-1,-1,fond)
        endif
        call drw3tx(siztxt*0.7,0.,0)
        do 1 i=1,nbnode(adress)-2
          call txt2d('+',1,xc(i),yc(i))
1       continue
 
c     visualisation du numero des refs des extremitees de l'element
c                      ===============================
c --------- 1 extremite --------------------
c     calcul du sens de l'ecriture et du centrage du text
      if(fissur(adress))then
        theta = mod( 2.5 * pi + atan2(vy(1),vx(1)) ,pi*2 )*2./pi
c        print *,' ext1 theta=',theta,' vx,vy=',vx(1),vy(1)
        if(theta.gt.1.and.theta.le.3.) then
          call ctrtxt(1.,0.5)
        else
          call ctrtxt(0.,0.5)
        endif
        theta = mod(theta+1,2.)-1
        j1=droit
      else
        call ctrtxt(0.,0.)
        theta = 0.
        j1=gauche
      endif
      do 5 j=gauche,j1
        nunur=nuref1(j,adress)
        if(nunur.ne.0)then
          if(mode.eq.0.or.mode.eq.1)then
            call ligh3(-1,-1,cou1rf(nunur))
          else
            call ligh3(-1,-1,fond)
          endif
          call strint(nunur,buf,i)
          call txt2d('*',1,xgen(1),ygen(1))
          if(fissur(adress))then
            call draw3(1)
            call thick(mince)
            call mov2to(xgen(1),ygen(1))
            call lin2of(vvx(j,1),vvy(j,1))
          endif
          call drw3tx(siztxt,theta,0)
          call txt2d('(' // buf(1:i) // ')',i+2
     +      ,xgen(1)+vvx(j,1),ygen(1)+vvy(j,1))
        endif
5     continue
c
c     2 extremite
c--------------------
c     calcul du sens de l'ecriture et du centrage du text
      if(fissur(adress))then
        theta = mod( 2.5 * pi + atan2(vy(3),vx(3)) ,pi*2 )*2./pi
        if(theta.gt.1.and.theta.le.3.) then
          call ctrtxt(0.,0.5)
        else
          call ctrtxt(1.,0.5)
        endif
        theta = mod(theta+1,2.)-1
        j1=droit
      else
        call ctrtxt(0.,0.)
        theta = 0.
        j1=gauche
      endif
      do 7 j=gauche,j1
        nunur=nuref2(j,adress)
        if(nunur.ne.0)then
          if(mode.eq.0.or.mode.eq.1)then
            call ligh3(-1,-1,cou1rf(nunur))
          else
            call ligh3(-1,-1,fond)
          endif
          call strint(nunur,buf,i)
          call drw3tx(siztxt*0.7,0.,0)
          call txt2d('*',1,xgen(3),ygen(3))
          if(fissur(adress))then
            call draw3(1)
            call thick(mince)
            call mov2to(xgen(3),ygen(3))
            call lin2of(vvx(j,3),vvy(j,3))
          endif
          call drw3tx(siztxt,theta,0)
          call txt2d('(' // buf(1:i) // ')',i+2
     +      ,xgen(3)+vvx(j,3),ygen(3)+vvy(j,3))
        endif
7     continue
      call thick(mince)
      call draw3(0)
      call ctrtxt(0.,0.)
      end
