      subroutine ztxt(txt,n,x,y,sens,ctx,cty,taille,drawtx)
      character*(*) txt
      integer n
      real x,y,sens,ctx,cty,taille
      external drawtx
c      trace d'un texte generique
c      elle s'adresse a ceux dont le terminal ne sait pas trace un
c       texte obliquement
c                ou qui ne sait pas decentrer un texte
c      ATTENTION: les caracteres restent verticaux, ce qui rend le
c       texte quasiment illisible
c              pour certains angles.....
c      cette programation n'est pas geniale
c      cette fonction peut etre utilisee dans un driver f3d ou dans
c       program utilisateur
 
c     Trace en X,Y le texte TXT de N caracteres de taille TAILLE de
c       sens de trace SENS
c         avec le centrage CTX,CTY
c     X,Y = position du texte en C.M.
c     SENS = direction de trace en fraction de pi/2
c     TAILLE = taille des caracteres en C.M.
c     CTX,CTY = centrage
c     DRAWTX = fonction qui trace UN caractere de taille TAILLE a une
c       position donnee ( en C.M.)
c          DRAWTX(CARAC,X,Y)
      integer i
      real dx,dy,nx,ny,long,xdeb,ydeb,eps
      double precision ang
      real pi
      parameter(pi=3.141592653)
      parameter(eps=0.1)
 
c      print*,'ztxt: n=',n
c      print*,'txt="',txt(1:n ),'"'
c      print*,' x=',x,' y=',y,' sens=',sens
c      print*,' ctx=',ctx,' cty=',cty,' taille=',taille
      ang=mod(sens*pi/2.d0,2.d0*pi)
c     longueur du texte en c.m.
      long=n*taille
      dx=long*cos(ang)
      dy=long*sin(ang)
      nx=-taille*sin(ang)
      ny=taille*cos(ang)
c     position initiale en c.m.
      xdeb=ctx*dx+cty*nx
      ydeb=ctx*dy+cty*ny
 
      xdeb=x-xdeb
      ydeb=y-ydeb
      do i=1,n
        if(ang.le.3.d0*pi/8.d0 .or. ang.ge.3.d0*pi/2.d0-eps)then
          call drawtx(txt(i:i),xdeb,ydeb)
        else
          call drawtx(txt(n-i+1:n-i+1),xdeb,ydeb)
        endif
        xdeb=xdeb+dx/n
        ydeb=ydeb+dy/n
      enddo
      end
