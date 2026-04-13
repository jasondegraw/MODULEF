      subroutine uncar_apollo(car,x,y)
      character*1 car
      real x,y
      include '/sys/ins/gpr.ins.ftn'
 
      common/coef_apollo/coef,taille_cm,size_scrn,mode,pad_g
      real coef,taille_cm,size_scrn(2)
      integer*2 mode,pad_g
      common /bensapollo_ecran/ size
      integer*2 size(2)
 
      integer*2 ix,iy
      integer ist
      logical lgq
 
      ix=min(max(x,-1000.),1000.)*coef
      iy=min(max(y,-1000.),1000.)*coef
      iy=size(2)-iy
      lgq=gpr_$acquire_display(ist)
      call gpr_$move(ix,iy,ist)
      call gpr_$text(car,int2(1),ist)
      call gpr_$release_display(ist)
      end
