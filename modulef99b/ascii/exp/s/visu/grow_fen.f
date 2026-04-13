      subroutine grow_fen(ptf,px1,py1,px2,py2)
      integer ptf
      real px1,py1,px2,py2  ! en % ecran
      include 'td2d.ins'
c ======================================================================
      integer i,j
      real xr,yr ! coor relative / fenetre designee 
      real x1,y1,x2,y2

c     conversion en c.m.
      x1=px1*(ecran(2)-ecran(1))+ecran(1)        
      y1=py1*(ecran(4)-ecran(3))+ecran(3)  
      x2=px2*(ecran(2)-ecran(1))+ecran(1)        
      y2=py2*(ecran(4)-ecran(3))+ecran(3)  
      call facf(f(1,ptf))
      xr=(x1-f(1,ptf))/(f(2,ptf)-f(1,ptf))   ! point de designation de la fenetre
      yr=(y1-f(3,ptf))/(f(4,ptf)-f(3,ptf))   ! en relatif / fenetre 
      if(xr.lt.0.5)then  ! a gauche 
        f(1,ptf)=min(x2,f(2,ptf))
      else               ! a droite 
        f(2,ptf)=max(x2,f(1,ptf))
      endif
      if(yr.lt.0.5)then  ! en bas 
        f(3,ptf)=min(y2,f(4,ptf))
      else               ! en haut 
        f(4,ptf)=max(y2,f(3,ptf))
      endif
      if(f(1,ptf).eq.f(2,ptf))then   ! teste si fenetre degeneree 
        if(f(2,ptf)+0.5.gt.ecran(2))then
          f(1,ptf)=f(1,ptf)-0.5
        else
          f(2,ptf)=f(2,ptf)+0.5
        endif
      endif
      if(f(3,ptf).eq.f(4,ptf))then   ! teste si fenetre degeneree 
        if(f(4,ptf)+0.5.gt.ecran(4))then
          f(3,ptf)=f(3,ptf)-0.5
        else
          f(4,ptf)=f(4,ptf)+0.5
        endif
      endif
      rf(1,ptf)=(f(1,ptf)-ecran(1))/(ecran(2)-ecran(1))
      rf(2,ptf)=(f(2,ptf)-ecran(1))/(ecran(2)-ecran(1))
      rf(3,ptf)=(f(3,ptf)-ecran(3))/(ecran(4)-ecran(3))
      rf(4,ptf)=(f(4,ptf)-ecran(3))/(ecran(4)-ecran(3))
      call cleare(ptecran)  ! met l'ecran dans sa couleur de fond 
      do i=1,level
        j=stkfen(i)
        call drwfen(j)
      enddo
cx      call ini_menus
      end
