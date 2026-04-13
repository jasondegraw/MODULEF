      real function atgadj(i,j,x1,y1,x2,y2)
      integer i,j
      real x1,y1,x2,y2
c
c     atgadj=angle/ox de la tangente a l'element de bd i
c             en son extremite  j (1 | 2)   de coordonnee x1,y1
c             l'autre extremitee a pour coordonnes x2,y2
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external atang2
      real atang2
 
      integer pt,n
      integer tgen(1:mxpdef)
      real xsp(0:mxpdef),ysp(0:mxpdef)
     +    ,dalpha,dx,dy,xx2,yy2,densit,dd
      integer nbgen
      real xgen(maxgen),ygen(maxgen)
 
c        print*,'atgadj:debug graphique de la tangente'
 
      if(bd(0,i).eq.segmen)then
        dx=x2-x1
        dy=y2-y1
      elseif(bd(0,i).eq.arc)then
        dalpha=sign(1.e-3,bd(5,i))
        if(j.eq.2)then
          dalpha=-dalpha
        endif
        dx=x1-bd(1,i)
        dy=y1-bd(2,i)
        xx2=bd(1,i)+dx*cos(dalpha) - dy*sin(dalpha)
        yy2=bd(2,i)+dx*sin(dalpha) + dy*cos(dalpha)
        dx=xx2-x1
        dy=yy2-y1
      elseif(bd(0,i).eq.spline)then
c       dans une premiere aproximation la tangente est donne par la droi
c       reliant deux points consecutifs
        pt=bd(2,i)
        n=0
1       continue
        if(pt.ne.nil)then
          if(n.lt.mxpdef)then
            n=n+1
            xsp(n)=bd(1,car(pt))
            ysp(n)=bd(2,car(pt))
          endif
          pt=cdr(pt)
          goto 1
        endif
        densit=1.
        call genspl(xsp,ysp,n,eps,densit,xgen,ygen,maxgen
     +                                   ,nbgen,tgen)
        if(nbgen.lt.2)then
          call scrtch('ATGADJ:SPLINE PAS DE POINTS GENERES')
          atgadj=0.
          return
        endif
        if(sqrt((xsp(n)-xsp(1))**2+(ysp(n)-ysp(1))**2).le.eps)then
c         cas  spline fermee, la tangence est la bissectrice entre le 2i
c         et l'avant dernier point
          dx=xgen(2)-xgen(nbgen-1)
          dy=ygen(2)-ygen(nbgen-1)
        elseif(j.eq.1)then
          dx=xgen(2)-xgen(1)
          dy=ygen(2)-ygen(1)
        elseif(j.eq.2)then
          dx=xgen(nbgen-1)-xgen(nbgen)
          dy=ygen(nbgen-1)-ygen(nbgen)
        endif
      endif
      dd=sqrt(dx**2+dy**2)
      if(dd.ge.eps)then
        dx=dx/dd
        dy=dy/dd
      endif
c      call thick(epais)
c      call mov2to(x1,y1)
c      call lin2of(dx*2.,dy*2.)
c      call thick(mince)
 
      atgadj=atang2(dy,dx)
 
      return
      end
