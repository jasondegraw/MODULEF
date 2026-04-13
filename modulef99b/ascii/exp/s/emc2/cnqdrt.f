      subroutine cnqdrt(cnq,d1,pt)
      double precision cnq(6),d1(0:3),pt(0:3,2)
c
c     pt = points d'intersections de la conique cnq et de la droite d1
c
c     la conique est sous le forme homogene
c             2          2
c     cnq(1)*x + cnq(2)*y + cnq(3) + cnq(4)*x*y + cnq(5)*x + cnq(6)*y =
c     d1 est sous la forme: d1(1)*x + d1(2)*y + d1(3) = 0
c        avec: d1(1)**2 + d1(2)**2 = 1
c
      include 'emc2_cr8.ins'
c
      double precision a,b,c,d,e,f,alpha,beta,gamma
      double precision aa,bb,cc
      double precision det,t1,t2
 
      double precision cnqp,cc1,cc2
      external cnqp
c
c      call drawcq(cnq)
 
      pt(0,1)=vide
      pt(0,2)=vide
      if(d1(0).eq.vide)return
 
c     pour que la conique s'ecrive sous la forme:
c        2     2
c     a*x + b*y + c*x*y + d*x + e*y + f
      a=cnq(1)
      b=cnq(2)
      c=cnq(4)
      d=cnq(5)
      e=cnq(6)
      f=cnq(3)
 
c     normalisation de la conique
      det=max(abs(a),abs(b),abs(c),abs(d),abs(e),abs(f))
      if(det.le.eps**4)return
      a=a/det
      b=b/det
      c=c/det
      d=d/det
      e=e/det
      f=f/det
 
      alpha=d1(1)
      beta =d1(2)
      gamma=d1(3)
 
c     d1 est sous la forme: alpha * x + beta * y + gamma = 0
c         avec alpha**2 + beta**2 = 1
c     ou bien sous la forme:
c       d = t * v + p
c     avec p= -alpha*gamma   et v= -beta
c             -beta*gamma          alpha
c     si t parametrise la droite d1 sous la forme:
c        x= -t * beta  - alpha * gamma
c        y=  t * alpha - beta  * gamma
c     en reportant ceci dans la conique,
c     les coefs de l'equation du 2 ieme degre en t sont:
c         2
c     aa*t + bb*t + cc=0
c
      aa= (beta**2)*a + (alpha**2)*b - alpha*beta*c
      bb= 2.*alpha*beta*gamma*(a - b) + gamma*c*(beta**2-alpha**2)
     +  - beta*d + alpha*e
      cc= (gamma**2)*((alpha**2)*a + (beta**2)*b + alpha*beta*c)
     +  -alpha*gamma*d - beta*gamma*e + f
 
      det=max(abs(aa),abs(bb),abs(cc))
      if(det.lt.eps**4)return
      aa=aa/det
      bb=bb/det
      cc=cc/det
      if(abs(aa).lt.eps**2)then
c       equation degeneree de degre 1
        if(abs(bb).lt.eps**2)then
          return
        else
          t1=-cc/bb
          t2=t1
        endif
      else
        det=(bb**2)-4.*aa*cc
        if(det.ge.0.)then
c         2 racines
          det=sqrt(det)
          t1=(-bb+det)/(2.*aa)
          t2=(-bb-det)/(2.*aa)
        else
c         pas de racines reelles
          return
        endif
      endif
c
c     d'ou les 2 points d'intersections:
      pt(0,1)=point
      pt(1,1)=-(alpha*gamma+t1*beta)
      pt(2,1)=t1*alpha-beta*gamma
      pt(0,2)=point
      pt(1,2)=-(alpha*gamma+t2*beta)
      pt(2,2)=t2*alpha-beta*gamma
c     verif si les points sont sur la conique
      cc1=cnqp(cnq,pt(0,1))
      cc2=cnqp(cnq,pt(0,2))
      if(max(abs(cc1),abs(cc2)).gt.eps)then
        print*,'ecart des points de la conique',cc1,cc2
      endif
      return
      end
