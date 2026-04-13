        subroutine getx11(x,y,string,mouse,n)
        real x,y
        integer n
        character*1 string,mouse(n)
 
      common/perx11/coef,xmm,ymm,xp,yp,xmin,xmax,ymin,ymax
     +      ,nufont
     +  ,x_pad,y_pad,dx_pad,dy_pad,x_aff,y_aff,dx_aff,dy_aff
c     coef de transformation des C.M. en pixels
      real coef
c     taille de l'ecran en mm et en pixe
      integer*4 xmm,ymm,xp,yp
      real xmin,xmax,ymin,ymax
      integer*4 nufont
c     tailles du pad et de la fenetre graphique en pixels
      integer *4 x_pad,y_pad,dx_pad,dy_pad,x_aff,y_aff,dx_aff,dy_aff
 
      integer*4 button,ix,iy
 
      call getxycx11(button,ix,iy)
      iy=dy_aff-iy
      x=ix/coef
      y=iy/coef
      if(button.eq.251)then
        string(1:1)=mouse(1)
      elseif(button.eq.252)then
        string(1:1)=mouse(2)
      elseif(button.eq.253)then
        string(1:1)=mouse(3)
      else
        string(1:1)=char(button)
      endif
      end
