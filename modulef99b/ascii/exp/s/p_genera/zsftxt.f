      subroutine zsftxt(txt,n,x,y,sens,ctx,cty,taille)
      character*(*) txt
      integer n
      real x,y,sens,ctx,cty,taille
c      trace d'un texte generique par SOFTWARE
c       ceci est la diffrence par rapport a ZTXT
c      elle s'adresse a ceux dont le terminal ne sait pas tracer un
c       texte obliquement
c               ou qui ne sait pas decentrer un texte
c      cette fonction peut etre utilisee dans un driver f3d ou dans
c       program utilisateur
 
c     Trace en X,Y le texte TXT de N caracteres de taille TAILLE de
c       sens de trace SENS
c         avec le centrage CTX,CTY
c     X,Y = position du texte en C.M.
c     SENS = direction de trace en fraction de pi/2
c     TAILLE = taille des caracteres en C.M.
c     CTX,CTY = centrage
 
      external zseg2,polic3
 
      integer i
      real dx,dy,nx,ny,long,pos(3),dir(3),angshr,hx,hy
      double precision ang
      real pi
      parameter(pi=3.141592653)
 
c      print*,'zsftxt: n=',n
c      print*,'  txt="',txt(1:n ),'"'
c      print*,'   x=',x,' y=',y,' sens=',sens
c      print*,'   ctx=',ctx,' cty=',cty,' taille=',taille
      ang=mod(sens*pi/2.d0,2.d0*pi)
c     longueur du texte en c.m.
      long=n*taille
      dx=long*cos(ang)
      dy=long*sin(ang)
      nx=-taille*sin(ang)
      ny=taille*cos(ang)
c     position initiale en c.m.
      pos(1)=ctx*dx+cty*nx
      pos(2)=ctx*dy+cty*ny
      pos(3)=0.
      pos(1)=x-pos(1)
      pos(2)=y-pos(2)
      dir(1)=taille*cos(ang)
      dir(2)=taille*sin(ang)
      dir(3)=0.
      angshr=0.
      hx=0.75*taille
      hy=taille
      call strsft(txt,n,pos,dir,dir,angshr,hx,hy,zseg2,polic3)
      end
