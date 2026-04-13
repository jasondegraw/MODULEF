      subroutine initf(ecra,pads,menus,genera,gestio)
      real ecra(4),pads(4),menus(4),genera(4),gestio(4)
       include 'td2d.ins'     
c ======================================================================
c     menus normal  (cy2... 1) 
c           gestion (cy3...cy2) 
c           menus   (0...cy3 ) 
      real cx1
      real cy1,cy2,cy3
               
      real ccx1
      real ccy1,ccy2,ccy3

      data cx1/0.75/   ! largeur de l'ecran)
      data cy1/0.25/  ! hauteur des pads  
      data cy2/0.8/
      data cy3/0.6/

      data ccx1/0.95/     ! largeur de l'ecran)
cx      data ccy1/0.6/      ! bas du menu genera 
      data ccy1/0.75/      ! bas du menu genera 
      data ccy2/0.01/
      data ccy3/0.5/


      if(norple)then   ! presentation normale de l'ecran 
        if(gstbut)then ! gestion de l'ecran sur boutons et sur touches
          cy3=0.6
        else           ! gestion de l'ecran sur touches uniquement
          cy3=cy2
        endif
c       fenetre de l'ecran
        if(in_soft)then
          ecra(1)=    tecran(1)
          ecra(2)=    tecran(2)
          ecra(3)=    tecran(3)
          ecra(4)=    tecran(4)
        else
          ecra(1)=    tecran(1)
          ecra(2)=cx1*tecran(2)
          ecra(3)=cy1*tecran(4)
          ecra(4)=    tecran(4)
        endif
c       fenetre des intxt et outxt  ( pads )
        pads(1)=    tecran(1)
        pads(2)=cx1*tecran(2)
        pads(3)=    tecran(3)
        pads(4)=cy1*tecran(4) 
c       fenetre des menus
        menus(1)=cx1*tecran(2)
        menus(2)=    tecran(2)
        menus(3)=    tecran(3)
        menus(4)=cy3*tecran(4)
c       fenetre de la gestion de l'ecran
        gestio(1)=cx1*tecran(2)
        gestio(2)=    tecran(2)
        gestio(3)=cy3*tecran(4)
        gestio(4)=cy2*tecran(4)
c       fenetre du menu genera
        genera(1)=cx1*tecran(2)
        genera(2)=    tecran(2)
        genera(3)=cy2*tecran(4)
        genera(4)=    tecran(4)
      else             ! presentation plein ecran 
        if(gstbut)then ! gestion de l'ecran sur boutons et sur touches
          ccy3=0.5
        else           ! gestion de l'ecran sur touches uniquement
          ccy3=ccy1
        endif
c       fenetre de l'ecran
        if(in_soft)then
          ecra(1)=    tecran(1)
          ecra(2)=    tecran(2)
          ecra(3)=    tecran(3)
          ecra(4)=    tecran(4)
        else
          ecra(1)=     tecran(1)
          ecra(2)=ccx1*tecran(2)
          ecra(3)=     tecran(3)
          ecra(4)=     tecran(4) 
        endif
c       fenetre des intxt et outxt  ( pads )
        pads(1)=ccx1*tecran(2)
        pads(2)=     tecran(2)
        pads(3)=     tecran(3)
        pads(4)=ccy2*tecran(4) 
c       fenetre des menus
        menus(1)=ccx1*tecran(2)
        menus(2)=     tecran(2)
        menus(3)=ccy2*tecran(4)
        menus(4)=ccy3*tecran(4)
c       fenetre de la gestion de l'ecran
        gestio(1)=ccx1*tecran(2)
        gestio(2)=    tecran(2)
        gestio(3)=ccy3*tecran(4)
        gestio(4)=ccy1*tecran(4)
c       fenetre du menu genera
        genera(1)=ccx1*tecran(2)
        genera(2)=     tecran(2)
        genera(3)=ccy1*tecran(4)
        genera(4)=     tecran(4)
      endif
      end
