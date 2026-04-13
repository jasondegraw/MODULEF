      subroutine acursp (x,y,nn,eps,acurv,nbacur,fx,fy)
      integer nn,nbacur
      real x(0:nn),y(0:nn),eps,acurv(nbacur),fx(nbacur),fy(nbacur)
c=======================================================================
c
c but : rend les coordonnees 'fx,fy' des 'nbacur' points dont on connait
c       curvilignes 'acurv' sur la spline  (0...1)
c
c parametres d'entree : x      : tableau des abcisses des points de cont
c --------------------- y      : tableau des ordonnees des points de con
c                       nn     : nombre de points
c                       eps    : les reels egaux a eps pres sont pris eg
c                       acurv  : tableau des abscisses curvilignes ( ord
c                       nbacur : taille du tableau acurv
c
c parametres de sortie : fx,fy : tableaux des coordonnees des points d'a
c                                curvilignes  acurv
c
c
c auteur :     saltel eric modulef 16/7/92c
c --------
c
       external tstrjt
       logical tstrjt
c
c
c           nombre maxi de noeuds sur un element de bd
      integer    mxnode
      parameter (mxnode=1111)    
c           nombre maxi de points de definition pour une spline
      integer mxpdef
      parameter(mxpdef=500)
c           nombre maxi de points generes sur la spline
      integer maxgen
      parameter(maxgen=2000)
      integer ndim
      parameter(ndim=2)
      real p(0:mxpdef,2)
c      real densit,xgen(maxgen),ygen(maxgen)
c      integer nbgen,tgen(1:mxpdef)
      real m(4,4),w(4,3),c(3),t,step,tg(2,3)
      real d,dd,ddd,cumul,lambda,cnew,cold,tt
      real a,xold,yold,xnew,ynew,longsp
      integer i,j,l,k,n,nd,ptacur,option
      real scal,normal(3)
      data m/ 2. , -2. ,  1. , 1.
     +      ,-3. ,  3. , -2. ,-1.
     +      , 0. ,  0. ,  1. , 0.
     +      , 1. ,  0. ,  0. , 0./
         
c     longueur de la spline
      option = 0 
C     Calcul de la longeur 
C     ---------------------
      longsp=0.
    
CW      densit=1.
CW7     continue
CW      call genspl(x,y,nn,eps,densit,xgen,ygen,maxgen
CW     +                                   ,nbgen,tgen)
CW      if(nbgen.ge.maxgen)then
CW        densit=densit/2.
CW        goto 7
CW      endif
CW      do 4 i=1,nbgen-1
CW       longsp=longsp+sqrt((xgen(i)-xgen(i+1))**2+(ygen(i)-ygen(i+1))**
CW4     continue
CW
      n=nn
      if(n.ge.mxpdef)then
c       ERREUR
        call scrtch('ERREUR:ACURSP: SPLINE AVEC TROP DE POINTS.'
     +       //' ON TRONQUE...')
         n=mxpdef-1
      endif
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
        endif
      endif
10    continue 
c     parcourt de la spline
      cumul=0.
      ptacur=1
      xold=p(1,1)
      yold=p(1,2)
c     abscisse curviligne precedante
      cold=0.
C     -- parcour des n-1 morceau ---- 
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

C --- un arc de spline 
c        do 87675 t=0.,1.-step+0.51*step,step
        do 87675 j=0,10
          t = step*j
          do 87676 nd=1,ndim
            c(nd)=(t**3*w(1,nd)+t**2*w(2,nd)+t*w(3,nd)+w(4,nd))
87676     continue
          xnew=c(1)
          ynew=c(2)
          cumul=cumul+sqrt((xnew-xold)**2+(ynew-yold)**2)
C  -- option = 0 => qnu de la longeur
C  -- option = 1 generation ---
          if(option.eq.1) then 
c          abscisse curviligne de xnew,ynew
            cnew=cumul/longsp
1          continue
           if(acurv(ptacur).le.cnew)then
c           acurv entre cold et cnew
            lambda=(acurv(ptacur)-cold)/(cnew-cold)
            tt=t-(1.-lambda)*step
            fx(ptacur)=(tt**3*w(1,1)+tt**2*w(2,1)+tt*w(3,1)+w(4,1))
            fy(ptacur)=(tt**3*w(1,2)+tt**2*w(2,2)+tt*w(3,2)+w(4,2))
            ptacur=ptacur+1
            if(ptacur.le.nbacur)then
              goto 1
            else
              return
            endif
           endif
          endif
          xold=xnew
          yold=ynew
          cold=cnew
87675   continue
87666 continue
      longsp = cumul
      option = option + 1
      if(option.eq.1) goto 10 
c      if(ptacur.le.nbacur)then
c        print*,'ERREUR:ACURSP: N''A PAS PU TOUT TRAITER???'
c        call scrtch('ERREUR:ACURSP: N''A PAS PU TOUT TRAITER???')
        print*,'ptacur=',ptacur,' nbacur=',nbacur,' nn=',nn
        do i=1,nbacur
          print*,i,'   acurv=',acurv(i),' fx=',fx(i),' fy=',fy(i)
        enddo
c      endif
      end  
