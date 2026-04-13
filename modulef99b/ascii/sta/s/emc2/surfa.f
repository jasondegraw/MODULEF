      real function surfa(xc,yc,xx1,yy1,alpha,nbnode,raison)
      real xx1,yy1,xc,yc,alpha,raison
      integer nbnode
c
c     renvoie la valeur de la surface en dessous de l'arc
c
      real surfs
      external surfs
 
      include 'emc2_cr8.ins'
 
      real x1,y1,x2,y2,dx,dy,dalpha,rap,xf,yf,a
      integer i
 
      dx=xx1-xc
      dy=yy1-yc
      xf=xc+dx*cos(alpha)-dy*sin(alpha)
      yf=yc+dx*sin(alpha)+dy*cos(alpha)
      if(abs(alpha-2.*pi).le.epsilo)then
        xf=xx1
        yf=yy1
      endif
      if(nbnode.le.2)then
        surfa=surfs(xx1,yy1,xf,yf)
      else
        if(raison.eq.1.)then
          dalpha=alpha/(nbnode-1)
        else
          rap=(raison-1.)/((raison**(nbnode-1))-1.)
          dalpha=alpha*rap
        endif
        x1=xx1
        y1=yy1
        a=0.
        surfa=0.
        do 1 i=1,nbnode-2
          a=a+dalpha
          x2=xc+dx*cos(a)-dy*sin(a)
          y2=yc+dx*sin(a)+dy*cos(a)
          dalpha=dalpha*raison
          surfa=surfa+surfs(x1,y1,x2,y2)
          x1=x2
          y1=y2
1       continue
        surfa=surfa+surfs(x1,y1,xf,yf)
      endif
      return
      end
