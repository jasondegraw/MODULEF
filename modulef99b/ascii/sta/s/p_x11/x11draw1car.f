      subroutine x11draw1car(car,x,y)
      character*1 car
      real x,y
c
      common/perx11/coef,xmm,ymm,xp,yp,xmin,xmax,ymin,ymax
     +      ,nufont
     +  ,x_pad,y_pad,dx_pad,dy_pad,x_aff,y_aff,dx_aff,dy_aff
c     coef de transformation des C.M. en pixels }
      real coef
c     taille de l'ecran en mm et en pixe
      integer*4 xmm,ymm,xp,yp
      real xmin,xmax,ymin,ymax
      integer*4 nufont
c     tailles du pad et de la fenetre graphique en pixels
      integer *4 x_pad,y_pad,dx_pad,dy_pad,x_aff,y_aff,dx_aff,dy_aff
 
 
      integer*4 ix,iy
 
      ix= coef*x
      iy= coef*y
      iy= dy_aff-iy
c      print*,'x11draw1car: car="',car,'"  x=',x,' y=',y
c     +      ,' ix=',ix,' iy=',iy
      call x11mark(car,ix,iy)
      end
