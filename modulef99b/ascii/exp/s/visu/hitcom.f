      integer function hitcom(xx1,yy1,tycd,res)
      real xx1,yy1   ! en % fenetre
      integer res,tycd
c     tycd =0  coord % fenetre
c     tycd =1  coord utilisateur
c     renvoie l'adresse de la decoration designee dans fmark par x,y en absolue
c     res = numero de l'extremitee designee
      include 'td2d.ins'
c ======================================================================
      integer adrc
      real dx,dy,a,cosa,sina,lx,ly,x1,y1,nx1,ny1,nx2,ny2
      real sc1,sc2,pvx,pvy,xc,yc,x2,y2,d1,d2,d3,d4,dist
      real x,y
      real msq(4),bbeta
      
      dx=f(2,fmark)-f(1,fmark)
      dy=f(4,fmark)-f(3,fmark)
      if(dimfen(fmark).eq.2)then
        call qmsq(masque(1,fmark),f(1,fmark),msq)
      else
        if(alpha(fmark).eq.0.)then
          call qmsq(masque(1,fmark),f(1,fmark),msq)
        else
          bbeta=atan(dy/dx*tan(alpha(fmark)))
          masque(1,fmark)=-tan(alpha(fmark))
          masque(2,fmark)=tan(alpha(fmark))
          masque(3,fmark)=-tan(bbeta)
          masque(4,fmark)=tan(bbeta)
          call qmsq(masque(1,fmark),f(1,fmark),msq)
        endif
      endif
c     conversion en cm.
      if(tycd.eq.0)then ! % fenetre
        x=f(1,fmark)+xx1*dx
        y=f(3,fmark)+yy1*dy
      else   ! coord utilisateur
        x=f(1,fmark)+(xx1-msq(1))/(msq(2)-msq(1))*dx
        y=f(3,fmark)+(yy1-msq(3))/(msq(4)-msq(3))*dy
      endif
      hitcom=0
      adrc=adcomm(fmark)
      dist=infini
1     continue
      if(adrc.gt.0)then
       if(chcomm(adrc).eq.chxcom)then
        if(chcomm(adrc).eq.ctext)then
          if(tccomm(0,adrc).eq.0)then
            xc=f(1,fmark)+p1comm(1,adrc)*dx !position du texte
            yc=f(3,fmark)+p1comm(2,adrc)*dy
          else
            xc=f(1,fmark)+(p1comm(1,adrc)-msq(1))/(msq(2)-msq(1))*dx
            yc=f(3,fmark)+(p1comm(2,adrc)-msq(3))/(msq(4)-msq(3))*dy
          endif
          a=sscomm(adrc)
          cosa=cos(a)
          sina=sin(a)
          lx=szcomm(adrc)*lcomm(adrc)
          ly=szcomm(adrc)
          x1=xc-ctcomm(1,adrc)*lx*cosa+ctcomm(2,adrc)*ly*sina
          y1=yc-ctcomm(1,adrc)*lx*sina-ctcomm(2,adrc)*ly*cosa
          nx1=lx*cosa
          ny1=lx*sina
          nx2=-ly*sina
          ny2=ly*cosa
c       teste si x,y est dans le rectangle x1,y1 (nx1,ny1) (nx2,ny2)
          pvx=x-x1
          pvy=y-y1
          sc1=(pvx*nx1+pvy*ny1)/lx
          sc2=(pvx*nx2+pvy*ny2)/ly
          if(sc1.ge.0..and.sc1.le.lx.and.sc2.ge.0..and.sc2.le.ly)then
            hitcom=adrc
            res=1
          endif
        elseif(chcomm(adrc).eq.ctrait)then
          if(tccomm(0,adrc).eq.0)then
            x1=f(1,fmark)+p1comm(1,adrc)*dx ! 1ere extremite)
            y1=f(3,fmark)+p1comm(2,adrc)*dy
          else
            x1=f(1,fmark)+(p1comm(1,adrc)-msq(1))/(msq(2)-msq(1))*dx
            y1=f(3,fmark)+(p1comm(2,adrc)-msq(3))/(msq(4)-msq(3))*dy
          endif
          if(tccomm(1,adrc).eq.0)then
            x2=f(1,fmark)+p2comm(1,adrc)*dx ! 2ieme extremite)
            y2=f(3,fmark)+p2comm(2,adrc)*dy
          else
            x2=f(1,fmark)+(p2comm(1,adrc)-msq(1))/(msq(2)-msq(1))*dx
            y2=f(3,fmark)+(p2comm(2,adrc)-msq(3))/(msq(4)-msq(3))*dy
          endif
          d1=sqrt((x-x1)**2+(y-y1)**2)
          d2=sqrt((x-x2)**2+(y-y2)**2)
          if(d1.lt.dist)then
            dist=d1
            res=1
            hitcom=adrc
          endif
          if(d2.lt.dist)then
            dist=d2
            res=3
            hitcom=adrc
          endif
        elseif(chcomm(adrc).eq.ccad
     +  .or.chcomm(adrc).eq.ciso
     +  .or.chcomm(adrc).eq.caxe
     +  )then
          if(tccomm(0,adrc).eq.0)then
            x1=f(1,fmark)+p1comm(1,adrc)*dx ! 1ere extremite)
            y1=f(3,fmark)+p1comm(2,adrc)*dy
          else
            x1=f(1,fmark)+(p1comm(1,adrc)-msq(1))/(msq(2)-msq(1))*dx
            y1=f(3,fmark)+(p1comm(2,adrc)-msq(3))/(msq(4)-msq(3))*dy
          endif
          if(tccomm(1,adrc).eq.0)then
            x2=f(1,fmark)+p2comm(1,adrc)*dx ! 2ieme extremite)
            y2=f(3,fmark)+p2comm(2,adrc)*dy
          else
            x2=f(1,fmark)+(p2comm(1,adrc)-msq(1))/(msq(2)-msq(1))*dx
            y2=f(3,fmark)+(p2comm(2,adrc)-msq(3))/(msq(4)-msq(3))*dy
          endif
          d1=sqrt((x-x1)**2+(y-y1)**2)
          d2=sqrt((x-x2)**2+(y-y1)**2)
          d3=sqrt((x-x2)**2+(y-y2)**2)
          d4=sqrt((x-x1)**2+(y-y2)**2)
          if(d1.lt.dist)then
            dist=d1
            res=1
            hitcom=adrc
          endif
          if(d2.lt.dist)then
            dist=d2
            res=2
            hitcom=adrc
          endif
          if(d3.lt.dist)then
            dist=d3
            res=3
            hitcom=adrc
          endif
          if(d4.lt.dist)then
            dist=d4
            res=4
            hitcom=adrc
          endif
        endif
       endif
       adrc=lkcomm(adrc)
       goto 1
      endif
      end
