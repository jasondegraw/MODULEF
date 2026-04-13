      subroutine qmsq(masqui,f,masque)
      real masqui(4),masque(4),f(4)
c     Calcule un masque non deformant permettant de voir masqui
c             dans la fenetre f
c    en in:
c       masqui = masque initial
c       f      = fenetre dans la quelle on veut voir
c    en out:
c       masque = masque non deformant pour la fenetre
c============================================================
      real dxf,dyf,cx,cy,dx,dy,h,masqu1(4),coef
      parameter(coef=1.001)
             
c     on prend un peu plus grand 
      dx=coef*0.5*(masqui(2)-masqui(1))
      dy=coef*0.5*(masqui(4)-masqui(3))
      cx=0.5*(masqui(1)+masqui(2))
      cy=0.5*(masqui(3)+masqui(4))

      dxf=0.5*(f(2)-f(1))
      dyf=0.5*(f(4)-f(3))
      if(dyf/dxf.lt.dy/dx)then
        h=dy/dyf
      else
        h=dx/dxf
      endif
      masque(1)=cx-dxf*h
      masque(2)=cx+dxf*h
      masque(3)=cy-dyf*h
      masque(4)=cy+dyf*h
      end
