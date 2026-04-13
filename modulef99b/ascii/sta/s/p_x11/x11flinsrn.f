      subroutine x11flinsrn(x1,y1,x2,y2)
      real x1,y1,x2,y2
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
 
 
      integer*4 ix1,iy1,ix2,iy2
 
c      print*,'x11flinsrn x1=',x1,' y1=',y1,' x2=',x2,' y2=',y2
c      print*,'     coef=',coef,' dy_aff=',dy_aff
      ix1= coef*x1
      iy1= coef*y1
      iy1=dy_aff- iy1
      ix2= coef*x2
      iy2= coef*y2
      iy2=dy_aff- iy2
c      print*,'  ix1=',ix1,' iy1=',iy1,' ix2=',ix2,' iy2=',iy2
      call x11linsrn(ix1,iy1,ix2,iy2)
      end
