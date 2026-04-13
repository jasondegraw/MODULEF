      logical function traspl ( x,y,n,eps,densit,tg1,tg2)
c
c=======================================================================
c
c but : approche les points ( x(i),y(i) ) de r2 par une courbe
c ----  et la tracer
c
c parametres d'entree : x      : tableau des abcisses
c --------------------- y      : tableau des ordonnees
c                       n      : nombre de points a tracer
c                       eps    : les reels egaux a eps pres sont pris eg
c                       densit : densite lineique de points de tracer
c
c parametres de sortie : densit : si densit est < 0 densit est rendu pos
c                      : tg1,tg2: tangentes aux 2 extremitees
c
c auteur :     saltel eric modulef 29/9/86
c --------
c
       external tstrjt
       logical tstrjt
      integer ndim
      parameter(ndim=2)
c
      integer n
      real x(0:n),y(0:n),densit,eps,tg1(ndim),tg2(ndim)
c
      integer mxpdef
      parameter(mxpdef=500)
      real p(0:mxpdef,ndim)
      real m(4,4),w(4,ndim),c(ndim),t,step,tg(2,ndim)
      real d,dd,ddd,old(ndim),depart(ndim)
      real a
      integer i,l,k,nd,epss
      real scal,normal(ndim)
      data m/ 2. , -2. ,  1. , 1.
     +      ,-3. ,  3. , -2. ,-1.
     +      , 0. ,  0. ,  1. , 0.
     +      , 1. ,  0. ,  0. , 0./
      data epss/1.e-3/

      traspl=.false.
      if(n.le.1)return
      depart(1)=x(1)
      depart(2)=y(1)
      old(1)=x(1)
      old(2)=y(1)
      do 87655 i=1,n
        p(i,1)=x(i)
        p(i,2)=y(i)
87655 continue
      step=0.1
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
        do 87675 t=0.,1.+0.51*step,step
          do 87676 nd=1,ndim
            c(nd)=(t**3*w(1,nd)+t**2*w(2,nd)+t*w(3,nd)+w(4,nd))
            tg2(nd)=c(nd)-old(nd)
            old(nd)=c(nd)
            if(i.eq.1.and.t.eq.step)then
              tg1(nd)=c(nd)-depart(nd)
            endif
87676     continue
          if(t.eq.0.)then
            call mov2to(c(1),c(2))
          else
            call lin2to(c(1),c(2))
          endif
87675   continue
87666 continue
      dd=0.
      ddd=0.
      do 87677 nd=1,ndim
        dd =dd +tg1(nd)**2
        ddd=ddd+tg2(nd)**2
87677 continue
      dd =sqrt(dd)
      ddd=sqrt(ddd)
      do 87678 nd=1,ndim
        tg1(nd)=tg1(nd)/dd
        tg2(nd)=tg2(nd)/ddd
87678 continue
      traspl=.true.
      end
