      subroutine genspl ( x,y,nn,eps,densit,xgen,ygen,maxgen,nbgen,tgen)
c=======================================================================
c
c but : approximer les points ( x(i),y(i) ) de r2 par une courbe
c ----  et la generer dans xgen,ygen
c
c parametres d'entree : x      : tableau des abcisses
c --------------------- y      : tableau des ordonnees
c                       nn     : nombre de points a tracer
c                       eps    : les reels egaux a eps pres sont pris eg
c                       densit : densite lineique de points de tracer
c
c parametres de sortie : densit : si densit est < 0 densit est rendu pos
c                        xgen,ygen,nbgen
c                        tgen: tableau de pointeurs sur xgen,ygen, indiq
c                              ou sont les points de definition
c
c
c auteur :     saltel eric modulef 29/9/86
c --------
c
       external tstrjt
       logical tstrjt
c
      integer maxgen,nbgen,nn,tgen(1:nn)
      real xgen(maxgen),ygen(maxgen),x(0:nn),y(0:nn),densit,eps
c
c           nombre maxi de points de definition pour une spline
      integer mxpdef
      parameter(mxpdef=500)
      real p(0:mxpdef,2)
      integer ndim
      parameter(ndim=2)
      real m(4,4),w(4,3),c(3),t,step,tg(2,3)
      real d,dd,ddd,epss
      real a
      integer i,j,l,k,nd
      real scal,normal(3)
      data m/ 2. , -2. ,  1. , 1.
     +      ,-3. ,  3. , -2. ,-1.
     +      , 0. ,  0. ,  1. , 0.
     +      , 1. ,  0. ,  0. , 0./
      data epss/1.e-5/
       
      n=nn
      if(n.ge.mxpdef)then
c       ERREURE
        call scrtch('ERREUR:GENSPL: SPLINE AVEC TROP DE POINTS.'
     +       //' ON TRONQUE')
         n=mxpdef-1
      endif
      do 87655 i=1,n
        p(i,1)=x(i)
        p(i,2)=y(i)
87655 continue
      if(nbgen.lt.0)then
        nbgen=maxgen
      endif
      step=0.1
      nbgen=0
c     teste si courbe fermee
      if(sqrt((p(1,1)-p(n,1))**2+(p(1,2)-p(n,2))**2).le.eps)then
c       courbe fermee, on rajoute en 0 le point n-1
c       courbe fermee, on rajoute en n+1 le point 2
        do 87656 i=1,ndim
          p(0,i)=p(n-1,i)
          p(n+1,i)=p(2,i)
87656   continue
      else
        if(n.eq.2)then
          do 87657 i=1,ndim
c           on rajoute un point p(0) virtuel symetrique de p(2)
c                           / point p(1)
            p(0,i)=2.*p(1,i)-p(2,i)
c           on rajoute un point  p(n+1) virtuel symetrique de p(n-1)
c                           / point p(n)
            p(n+1,i)=2.*p(n,i)-p(n-1,i)
87657     continue
        else
          dd=0.
          do 87658 i=1,ndim
c           longueur p(1),p(2)
            dd=dd+(p(2,i)-p(1,i))**2
87658     continue
          dd=sqrt(dd)
          if(dd.eq.0.)dd=1.
          do 87659 i=1,ndim
c           normale au plan mediateur de p(1),p(2)
            normal(i)=(p(2,i)-p(1,i))/dd
87659     continue
          d=0.
          scal=0.
          do 87660 i=1,ndim
c           coef d du plan mediateur
            d   =d   -normal(i)*(p(1,i)+p(2,i))*0.5
c           produit scalaire   normal.p(3)
            scal=scal+normal(i)*p(3,i)
87660     continue
c         on rajoute un point p(0) virtuel symetrique de p(3)
c                      / plan mediateur
          do 87661 i=1,ndim
            p(0,i)=p(3,i)-2.*(d+scal)*normal(i)
87661     continue
c          call mov2to((p(1,1)+p(2,1))/2.,(p(1,2)+p(2,2))/2.)
c          call lin2of(normal(2),-normal(1))
c          call txt2d('0',1,p(0,1),p(0,2))
          dd=0.
          do 87662 i=1,ndim
c           longueur p(n-1),p(n)
            dd=dd+(p(n-1,i)-p(n,i))**2
87662     continue
          dd=sqrt(dd)
          if(dd.eq.0.)dd=1.
          do 87663 i=1,ndim
c           normale au plan mediateur de p(n-1),p(n)
            normal(i)=(p(n,i)-p(n-1,i))/dd
87663     continue
          d=0.
          scal=0.
          do 87664 i=1,ndim
c           coef d du plan mediateur
            d   =d   -normal(i)*(p(n-1,i)+p(n,i))*0.5
c           produit scalaire normal.p(n-2)
            scal=scal+normal(i)*p(n-2,i)
87664     continue
c         on rajoute un point p(n+1) virtuel symetrique de p(n-2)
c                      / plan mediateur
          do 87665 i=1,ndim
            p(n+1,i)=p(n-2,i)-2.*(d+scal)*normal(i)
87665     continue
c          call mov2to((p(n-1,1)+p(n,1))/2.,(p(n-1,2)+p(n,2))/2.)
c          call lin2of(normal(2),-normal(1))
c          call txt2d('n+1',3,p(n+1,1),p(n+1,2))
        endif
      endif
      do 87666  i=1,n-1
c       longueur de p(i),p(i+1)
        d=0.
        do 87667 nd=1,ndim
          d=d+(p(i,nd)-p(i+1,nd))**2
87667   continue
        d=sqrt(d)
c       longueur de p(i+1),p(i-1)
        dd=0.
        do 87668 nd=1,ndim
          dd=dd+(p(i+1,nd)-p(i-1,nd))**2
87668   continue
        dd=sqrt(dd)
c       longueur de p(i),p(i+2)
        ddd=0.
        do 87669 nd=1,ndim
          ddd=ddd+(p(i,nd)-p(i+2,nd))**2
87669   continue
        ddd=sqrt(ddd)
        if(dd.le.1.e-5*d)then
          dd=1.
        endif
        if(ddd.le.1.e-5*d)then
          ddd=1.
        endif
c       calcul des tangentes aux 2 points p(i) et p(i+1)
              a=min(d , 0.5*dd , 0.5*ddd)
        do 87670 nd=1,ndim
          tg(1,nd)=a*((p(i+1,nd)-p(i-1,nd))/dd)
          tg(2,nd)=a*((p(i+2,nd)  -p(i,nd))/ddd)
87670   continue
        do 87671 nd=1,ndim
          do 87672  k=1,4
            w(k,nd)=0.
            do 87673  l=1,2
              w(k,nd)=w(k,nd)+m(l,k)*p(i+l-1,nd)
87673       continue
            do 87674  l=3,4
              w(k,nd)=w(k,nd)+m(l,k)*tg(l-2,nd)
87674       continue
87672     continue
87671   continue
        tgen(i)=nbgen+1
        do 87675 t=0.,1.-step+0.51*step,step
          do 87676 nd=1,ndim
            c(nd)=(t**3*w(1,nd)+t**2*w(2,nd)+t*w(3,nd)+w(4,nd))
87676     continue
          if(nbgen.lt.maxgen-1)then
            nbgen=nbgen+1
            xgen(nbgen)=c(1)
            ygen(nbgen)=c(2)
          endif
87675   continue
87666 continue
      nbgen=nbgen+1
      xgen(nbgen)=x(n)
      ygen(nbgen)=y(n)
      tgen(n)=nbgen+1
      j = 1
      do 87777 i=2,nbgen
       if(abs(xgen(i-1)-xgen(i))+abs(ygen(i-1)-ygen(i)).ne.0) then
         j = j + 1
         xgen(j)=xgen(i)
         ygen(j)=ygen(i)
       endif
87777 continue
      if(j.ne.nbgen) then
        print *,' BIZARRE genspl : il y a des points doubles'
      endif
      nbgen = j
      return
      end
