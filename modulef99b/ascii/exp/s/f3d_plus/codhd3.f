      subroutine codhd3
      common/f3dhd3/iprec,atd,atp,anivd,anivp,disque,nbniv,dimx,
     stp(16,64),td(16,64),nivd(64),xmin,xmax,fx1,fy1,ityphd,
     snivp(64),xpmin,xpmax,pente,a,bx,by,c,dx,dy,
     sinit,flager,ligne,lastpt,rxlast,rylast,longd,
     sx1,x2,y1,y2,is,rxfrst,ryfrst,isp,is0,cdext1,cdext2
      integer x1,x2,y1,y2,is
      integer iprec,atd,atp,anivd,anivp,disque,nbniv,dimx
      integer xpmin,xpmax,td,tp,nivp,nivd
      integer xmin,xmax
      logical init,flager, ligne,lastpt,cdext1,cdext2
c
      integer xc,xlast,ylast,xcmem,xdeb,ydeb
      logical linehd,debut
c     xcmem=abscisse courante dans les tableaux en memoire
c     xc=abscisse courante dans les tableaux disque
c     debut permet la reinitialisation du 1 pt d'un segment lorsque
c     toute la droite precedente etait vue
c     linehd=.true. si point cache, .false  si point vu
c
c
c2000  format(1x,'x1,y1,x2,y2',4(2x,i4),'init,flager,ligne,laspt'
c     s,4(2x,l2))
c2001  format(1x,'indice dans nivd = ',i2)
c2300  format(1x,' xmin = ',i6,'  xmax = ',i6,' xc = ',i6,'  xcmem=',i6)
c3000  format(1x,'nivd,nivp,tp(niveau)',3(2x,i4))
c
c
c      call assign('a,m:lo,t:lp,n:0')
c      print*,'codhd3'
cc      write(7,2000)x1,y1,x2,y2,init,flager,ligne,lastpt
c
c     mise a jour des extremum du plan courant
      xpmin=min0(x1,x2,xpmin)
      xpmax=max0(x1,x2,xpmax)
c
      debut=.true.
      xdeb=x1
      ydeb=y1
      xlast=x1
      ylast=y1
c     on initialise a point caches
      linehd=.true.
c
c      print*,'debut boucle 1000'
c
      xc=x1
      xcmem=xc-xmin+1
c
cc      write(7,2300) xmin,xmax,xc,xcmem
1001  continue
c
c     boucle 1000 ( do 1000 xc=x1,x2,is )
      if ((xc-x2)*is.lt.0) then
        goto 1002
      elseif((xc-x2)*is.eq.0) then
        goto 1002
      else
        goto 1000
      endif
1002  continue
c
      if((xc.ge.xmin).and.(xc.le.xmax)) goto 6000
c
c     xc n'est pas dans le tab.
c     on sauve les tab. sur disque
c     sauve entre xmin et xmax inclus
cc      print*,'on sauve  tp et nivp'
c
      call hd3sav(1)
c
c
c
c     calcul des nouvelles adresses et lecture sur disque
      if(xc.lt.1.or.xc.gt.iprec)goto 1220
c
      if (is.lt.0) then
        goto 1300
      elseif(is.eq.0) then
        goto 1210
      else
        goto 1210
      endif
c
1210  continue
c     is est > ou =0
      xmin=xc
      xmax=min0(iprec,xc+dimx-1)
      goto 1500
c
1300  continue
c     is<0
      xmax=xc
      xmin=max0(1,xc-dimx+1)
1500  continue
      xcmem=xc-xmin+1
c
c     lecture des tab. sur disques
cc      write(7,2300)xmin,xmax,xc,xcmem
      call hd3sav(0)
c
6000  continue
      if (is.lt.0) then
        goto 6001
      elseif(is.eq.0) then
        goto 6100
      else
        goto 6001
      endif
6001  continue
c
c     calcul de l'ordonnee du point xc
c
      iy=ifix(pente*(float(xc)-fx1)+fy1+0.5)
c
c   recherche de l indice du point dans nivd
c
      if (nivd(xcmem).lt.0) then
        goto 8000
      elseif(nivd(xcmem).eq.0) then
        goto 8120
      else
        goto 8000
      endif
8000  niveau=nivd(xcmem)
      do 8100 j=1,niveau
c     si iy = td alors il est au dessus
c       ( voir flphd3 )
      if (iy-iabs(td(j,xcmem)).lt.0) then
        goto 8110
      elseif(iy-iabs(td(j,xcmem)).eq.0) then
        goto 8100
      else
        goto 8100
      endif
8100  continue
c
8110  indice=j-1
      goto 8130
c
8120  indice=0
8130  continue
c
c   xcmem,iy,indice sont connus  ils sont dans les bons tab
c   si init=true on initialise
c
cc      write(7,2001)indice
      if(init.or.debut)goto 8400
      if (indice-ilast.lt.0) then
        goto 8200
      elseif(indice-ilast.eq.0) then
        goto 8600
      else
        goto 8200
      endif
8400  continue
      init=.false.
      debut=.false.
8200  continue
      ilast=indice
      if (mod(indice,2).lt.0) then
        goto 8500
      elseif(mod(indice,2).eq.0) then
        goto 8460
      else
        goto 8500
      endif
c
8460  continue
c  le point est visible
c     test la visibilite du precedant
      if(.not.linehd)goto 8600
c     le precedant etait cache
c     materialisation des lignes cachees
      if (ityphd.lt.0) then
        goto 8462
      elseif(ityphd.eq.0) then
        goto 8461
      else
        goto 8461
      endif
8461  continue
      call draw3(ityphd)
      call trahd3(xdeb,ydeb,xlast,ylast)
      call draw3(0)
8462  continue
      xdeb=xc
      ydeb=iy
      linehd=.false.
      goto 8600
c
8500  continue
c      print*,'le point est cachee'
c     test la visibilite du precedant
      if(linehd)goto 8600
c     le precedant etait vu (on trace)
      call trahd3(xdeb,ydeb,xlast,ylast)
      xdeb=xc
      ydeb=iy
      linehd=.true.
c
c
8600  xlast=xc
      ylast=iy
c
c  on code si il le faut
c
      if(ligne) goto 8701
c     tests pour le codage des extremitees du segment
      if(xc.ne.x1)goto 8702
      if(.not.cdext1)goto 8701
8702  continue
      if(xc.ne.x2)goto 8703
      if(.not.cdext2)goto 8701
8703  continue
c     test si debordement des niveaux de tp
      if (nivp(xcmem)-nbniv.lt.0) then
        goto 8700
      elseif(nivp(xcmem)-nbniv.eq.0) then
        goto 8700
      else
        goto 9990
      endif
8700  continue
      nivp(xcmem)=nivp(xcmem)+1
c      si point cache on sauve  -iy
      if(linehd)iy=-iy
      niveau=nivp(xcmem)
      tp(niveau,xcmem)=iy
8701  continue
cc      write(7,3000)nivd(xcmem),nivp(xcmem),tp(niveau,xcmem)
      xcmem=xcmem+is
      xc=xc+is
      goto 1001
c
c     fin de la boucle de codage
c
c
c
1000   continue
c      print*,'fin boucle 1000'
cc      write(7,2300) xmin,xmax,xc,xcmem
c
c     on a termine la boucle
      if(linehd)goto 1100
c     le dernier segment etait visible
c     on trace de xdeb a xlast
1112  continue
      call trahd3(xdeb,ydeb,xlast,ylast)
      call draw3(0)
1110  continue
      return
1100  continue
      if (ityphd.lt.0) then
        goto 1110
      elseif(ityphd.eq.0) then
        goto 1111
      else
        goto 1111
      endif
1111  continue
      call draw3(ityphd)
      goto 1112
c
6100  continue
c
c     on trace la verticale
      call vrthd3(xc,y1,y2,td(1,xcmem),nivd(xcmem),ityphd)
      return
c
c
1220  continue
c     on sort du tab. (par erreur de donnees)
c
c      write(7,2000)x1,y1,x2,y2,init,flager,ligne,lastpt
c      write(7,2300) xmin,xmax,xc
      print*,'erreur:on sort des tabs. faite un decoupage'
1221  continue
      print*,'   on ne fait plus rien'
      flager=.true.
      return
c
c
9990  continue
      print*,'on a depasse la capacite du tableau en niveaux'
      goto 1221
      end
