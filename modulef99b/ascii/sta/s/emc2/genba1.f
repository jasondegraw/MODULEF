      subroutine  genba1(label,ax,ptcomp,xr,yr,nxr,nyr,colorg)
      integer label,ptcomp
      real ax(0:5)
c     on prend la composante ptcomp
c     et on considere que l'axe de rotation est l'axe ax (droite)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external verifc,colorf,atang2
      real verifc,atang2
      integer colorf
 
      character*80 fichie
      integer i,j
      real    cc(0:5),dx,dy,ddx,ddy,dd,ress,hh
      integer nurf1,nurf2,m,siznam
      integer adress,adres2,pttbd,nuextr,pt,nbss,nbb,nbnd
      integer colorg(mxbd)
      real xr(mxbd),yr(mxbd),nxr(mxbd),nyr(mxbd)
      real orig0(0:3),orig1(0:3),ang,deltax,deltay,a11,a12,a21,a22
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
       integer intg,type,contrs,mini,maxi
       real reel,minr,maxr
       logical bool
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
 
      nbss=0
      if(ptcomp.eq.nil)then
        call scrtch('GENBAS:IL N''Y A RIEN A GENERER POUR VISION')
        return
      endif
 
c     angle des axes oy avec ax
      ang=pi/2.-atang2(ax(1),-ax(2))
c     coef rotation d'un angle angle
      a11=cos(ang)
      a22=a11
      a12=-sin(ang)
      a21=-a12
c     deplacement d'origine
      orig0(0)=0.
      orig0(1)=0.
      orig0(2)=0.
      call pjp1d(orig1,orig0,ax,0.)
      deltax=orig0(1)-orig1(1)
      deltay=orig0(2)-orig1(2)
 
c     parcourt de la composante  exterieure
      adress=caar(ptcomp)
      adres2=adress
      nuextr=cdar(ptcomp)
      pttbd=adress
c     on suit les chainages conx a partir de adress
c     jusqu"a ce que l'on retrouve adres2
2     continue
 
        i=pttbd
        nbnode(i)=max(nbnode(i),2)
        nbnd=nbnode(i)
        nurf1=nuref1(gauche,i)
        nurf2=nuref2(gauche,i)
        ress=raison(i)
        if(raison(i).le.0.)then
          raison(i)=1.
          ress=1.
        endif
 
        cc(0)=bd(0,i)
        cc(1)=bd(1,i)
        cc(2)=bd(2,i)
        cc(3)=bd(3,i)
        cc(4)=bd(4,i)
        cc(5)=bd(5,i)
        if(nuextr.eq.droit)then
c         composante droite
c        inverser arc ou segment ou spline
         if(cc(0).eq.arc)then
           dx=cc(3)-cc(1)
           dy=cc(4)-cc(2)
           cc(3)=cc(1)+dx*cos(cc(5)) - dy*sin(cc(5))
           cc(4)=cc(2)+dx*sin(cc(5)) + dy*cos(cc(5))
           cc(5)=-cc(5)
         elseif(cc(0).eq.segmen)then
           dx=cc(1)
           cc(1)=cc(3)
           cc(3)=dx
           dy=cc(2)
           cc(2)=cc(4)
           cc(4)=dy
         elseif(cc(0).eq.spline)then
           cc(2)=revers(int(cc(2)))
         endif
         m=nurf1
         nurf1=nurf2
         nurf2=m
c        on inverse la raison
         ress=1./ress
        else
c         composante gauche
        endif
 
        if(cc(0).eq.arc)then
c         premier point
          nbss=nbss+1
          xr(nbss)=cc(3)
          yr(nbss)=cc(4)
          colorg(nbss)=colorf(nurf1)
c         generation des points intermediaires
          nbss=nbss+1
        elseif(cc(0).eq.spline)then
c         premier point
          nbss=nbss+1
          xr(nbss)=bd(1,car(int(cc(2))))
          yr(nbss)=bd(2,car(int(cc(2))))
          colorg(nbss)=colorf(nurf1)
c         generation des points intermediaires
          nbss=nbss+1
        elseif(cc(0).eq.segmen)then
c         premier point
          nbss=nbss+1
          xr(nbss)=cc(1)
          yr(nbss)=cc(2)
          colorg(nbss)=colorf(nurf1)
c         generation des points intermediaires
          nbss=nbss+1
        endif
        call gnin(cc,xr(nbss),yr(nbss),nbnd,ress)
 
      do 1 j=nbss,nbss+nbnd-3
        colorg(j)=colorf(nuref(gauche,i))
1     continue
 
      nbss=nbss+nbnd-3
 
      pt=conx(nuextr,pttbd)
      nuextr=cnx(nuextr,pttbd)
      pttbd=pt
      if(pttbd.ne.adres2.or.nuextr.ne.cdar(ptcomp))then
        goto 2
      endif
c
c     changement d'axe pour rotation
      do 4 i=1,nbss
        dx=xr(i)+deltax
        dy=yr(i)+deltay
        xr(i)=  dx*a11 + dy*a12
        yr(i)=  dx*a21 + dy*a22
4     continue
 
c     calcul des normales
      do 3 i=1,nbss
        if(i.eq.1)then
c         premier point
          dx=(xr(i)-xr(nbss))
          dy=(yr(i)-yr(nbss))
        else
c         pas le premier point
          dx=(xr(i)-xr(i-1))
          dy=(yr(i)-yr(i-1))
        endif
        dd=sqrt(dx**2+dy**2)
        if(dd.eq.0.)then
          dd=1.
        endif
        dx=dx/dd
        dy=dy/dd
        if(i.ne.nbss)then
c         pas le dernier point
          ddx=(xr(i+1)-xr(i))
          ddy=(yr(i+1)-yr(i))
        else
c         dernier point
          ddx=(xr(1)-xr(i))
          ddy=(yr(1)-yr(i))
        endif
        dd=sqrt(ddx**2+ddy**2)
        if(dd.eq.0.)then
          dd=1.
        endif
        ddx=ddx/dd
        ddy=ddy/dd
        dx=dx+ddx
        dy=dy+ddy
        dd=sqrt(dx**2+dy**2)
        if(dd.eq.0.)then
          dd=1.
        endif
        dx=dx/dd
        dy=dy/dd
        nxr(i)=dy
        nyr(i)=-dx
3     continue
 
c      call noirci(fentre)
c      call ligh3(-1,-1,pafond)
c      call thick(mince)
c      call draw3(0)
c      call curven(xr,yr,nxr,nyr,nbss)
 
 
9001  continue
      call intext('Donnez le prefix des noms de fichiers de generation:'#FR
C     call intext('give the prefix part of file''s name for generation:'#GB
     +         ,70,fichie,i)
      if(i.eq.0) then
        call scrtch('nom de fichier vide, on abandonne !')              #FR
C       call scrtch('file name empty => cancel !')                      #GB
       return
      endif
      siznam=i
 
c     generation d'un fichier .set
      if(fouvri(label,fichie(1:siznam)//exset,'unformatted',4*nbss)
     +  .ne.0)then
        call scrtch('PB dans open de votre fichier, changer de nom.')
        goto 9001
      endif
      write(label)nbss
      write(label)(xr(i),i=1,nbss)
      write(label)(yr(i),i=1,nbss)
      write(label)(0.,i=1,nbss)
      write(label)(nxr(i),i=1,nbss)
      write(label)(nyr(i),i=1,nbss)
      write(label)(0.,i=1,nbss)
      write(label)(colorg(i),i=1,nbss)
      close (label)
 
c     generation d'un fichier .bas
      fichie(siznam+1:)=exbase
      if(fouvri(label,fichie,'unformatted',0).ne.0) then
        call scrtch('PB dans open de votre fichier, changer de nom.')
        goto 9001
      endif
      fichie=' '
      mini=1
      maxi=4
      minr=0.
      maxr=1.e+4
      contrs=1
      type=1
      call innum('Hauteur entre les deux bases (avec un . decimal):'
     +    ,reel,intg,bool,type,contrs,mini,maxi,minr,maxr)
      hh=reel
c      print*,' hauteur=',hh
c     deux bases
      nbb=2
      write(label)nbb
      write(label)nbss
      do 22 j=1,nbb
        write(label)(xr(i),i=1,nbss)
        write(label)(yr(i),i=1,nbss)
        if(j.eq.1)then
          write(label)(0.,i=1,nbss)
        else
          write(label)(hh,i=1,nbss)
        endif
        write(label)(nxr(i),i=1,nbss)
        write(label)(nyr(i),i=1,nbss)
        write(label)(0.,i=1,nbss)
22    continue
      write(label)(colorg(i),i=1,nbss)
      close (label)
c      print*,('colorg(',i,')=',colorg(i),i=1,nbss)
c      end
c
c
c      subroutine curven(xr,yr,nxr,nyr,nbss)
c      integer nbss
c      real xr(nbss),yr(nbss),nxr(nbss),nyr(nbss)
c      integer i
c
c      do i=1,nbss-1
c
c        call mov2to(xr(i),yr(i))
c        call lin2to(xr(i+1),yr(i+1))
cc       normale
c        if(xr(i).eq.xr(i+1).and.yr(i).eq.yr(i+1))then
c          call thick(0.6)
c        endif
c        call mov2to(xr(i),yr(i))
c        call lin2of(nxr(i),nyr(i))
c      enddo
cc     fermeture
c      call mov2to(xr(nbss),yr(nbss))
c      call lin2to(xr(1),yr(1))
c      call mov2to(xr(nbss),yr(nbss))
c      call lin2of(nxr(nbss),nyr(nbss))
c      call thick(0.1)
      end
