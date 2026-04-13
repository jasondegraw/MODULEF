      subroutine valcur(ptbut,val)
      integer ptbut
      real val
c     mise a jour du curseur de type "curs" avec une valeur val
c     en in:
c       ptbut = pointeur sur le bouton
c       val   = valeur a affecter au curseur (potentiometre)
       include 'boutons.ins'
c ======================================================================
      integer colfnd,coltxt
      real hs,h,posx,posy,hg,prop,haut,larg,eps,ls
      real sinus,cosinu,hc,xycmb(4)
      character*32 tval
      integer  i,ltval

      if(.not.affic(ptbut))then
        valgra(ptbut)=min(max(val,minmax(1,ptbut)),minmax(2,ptbut))
        return
      endif
      call clip(.false.)
      call colbut(ptbut,colfnd,coltxt)
      call draw3(0)
      call thick(mince) 
      call ligh3(-1,-1,colfnd)  ! couleur pour effacement 
      call ctrtxt(0.,0.)
      haut=xycm(4,ptbut)-xycm(3,ptbut) ! hauteur du bouton
      larg=xycm(2,ptbut)-xycm(1,ptbut) ! largeur du bouton 
      do i=1,4
        xycmb(i)=xycm(i,ptbut)
      enddo 
cx      eps=1.e-3*max(abs(minmax(1,ptbut)),abs(minmax(2,ptbut)) )
cx      eps=eps/(5.*nbgrad(ptbut))
      eps=2.e-3/(abs(minmax(1,ptbut))+abs(minmax(2,ptbut)))

      goto(1,1,2,3,4,5),appear(ptbut)+1
1     continue ! apparence =0 ou apparence =1 
        hs=propty*haut ! hauteur zone texte ou valeur
        h=rh*haut*(1.-2.*propty )      !hauteur des graduations: on coupe le bouton a proptx 
        hg=(1.-rh)*haut*(1.-2.*propty) !demi  hauteur de l'aiguille 
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
c       effacement de l'aiguille
        posx=xycm(1,ptbut)+ prop*larg
        posy=xycm(4,ptbut)
        call needle(posx,posy,hg,ptbut)
c       effacement de la zone de la valeur
        call debfac(0)
         call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
        call finfac
        call ligh3(-1,-1,coltxt)    ! couleur de trace 
c       retrace le contour efface
        call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
c       affichage de l'aiguille
        valgra(ptbut)=min(max(val,minmax(1,ptbut)),minmax(2,ptbut))
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        posx=xycm(1,ptbut)+ prop*larg
        call needle(posx,posy,hg,ptbut)
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
c       impression de la valeur
        if(ltval.gt.0)then
          call drw3tx(min(siztxt(ptbut),larg/(ltval+1),0.6),0.,0)
cx          call ctrtxt(0.5,0.5)
cx          call txtsrn(tval(1:ltval),ltval
cx     +                 ,xycm(1,ptbut)+larg/2.
cx     +                 ,xycm(3,ptbut)+hs/2. )
          xycmb(4)=xycmb(3)+hs
          call drintx(ptbut,xycmb,tval(1:ltval))  
        endif
        call ctrtxt(0.,0.)
        return

2     continue ! apparence =2 
        ls=proptx*larg   ! largeur zone texte vertical 
        hs=propty*haut   ! hauteur zone texte ou valeur horizontal
        h=rh*(larg-2.*ls)       ! hauteur des graduations: on coupe le bouton a proptx 
        hg=(1.-rh)*(larg-2.*ls) ! demi  hauteur de l'aiguille 
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        posx=xycm(2,ptbut)
        posy=xycm(3,ptbut)+ prop*(haut-hs) +hs
c       effacement de l'aiguille
        call needle(posx,posy,hg,ptbut)
c       effacement de la zone de la valeur
        call debfac(0)
         call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
        call finfac
        call ligh3(-1,-1,coltxt) ! couleur de trace 
c       retrace le contour efface
        call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
c       affichage de l'aiguille
        valgra(ptbut)=min(max(val,minmax(1,ptbut)),minmax(2,ptbut))
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        posy=xycm(3,ptbut)+ prop*(haut-hs) +hs
        call needle(posx,posy,hg,ptbut)
c       impression de la valeur       
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
        if(ltval.gt.0)then
          call drw3tx(min(siztxt(ptbut),larg/(ltval+1),0.6),0.,0)
cx          call ctrtxt(0.5,0.5)
cx          call txtsrn(tval(1:ltval),ltval
cx     +                 ,xycm(1,ptbut)+larg/2.
cx     +                 ,xycm(3,ptbut)+hs/2. )
          xycmb(4)=xycmb(3)+hs
          call drintx(ptbut,xycmb,tval(1:ltval))  
        endif
        call ctrtxt(0.,0.)
        return
3     continue ! curseur angulaire horizontal
        hs=propty*haut ! hauteur zone texte ou valeur horizontal
        hc=haut*(1-2.*propty)  ! hauteur dans la quelle on va mettre le cadran 
        h=min(hc,larg)/8.  ! hauteur des graduations 
c       effacement de l'aiguille
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        sinus =sin( angles(1,ptbut)+prop*angles(2,ptbut))
        cosinu=cos( angles(1,ptbut)+prop*angles(2,ptbut))
        posx=centre(1,ptbut)+rayon(ptbut)*cosinu
        posy=centre(2,ptbut)+rayon(ptbut)*sinus
        call needle(posx,posy,hg,ptbut)
c       effacement de la zone de la valeur
        call debfac(0)
         call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
        call finfac
        call ligh3(-1,-1,coltxt) ! couleur de trace 
c       retrace le contour efface
        call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
c       affichage de l'aiguille
        valgra(ptbut)=min(max(val,minmax(1,ptbut)),minmax(2,ptbut))
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        sinus =sin( angles(1,ptbut)+prop*angles(2,ptbut))
        cosinu=cos( angles(1,ptbut)+prop*angles(2,ptbut))
        posx=centre(1,ptbut)+rayon(ptbut)*cosinu
        posy=centre(2,ptbut)+rayon(ptbut)*sinus
        call needle(posx,posy,hg,ptbut)
c       impression de la valeur
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
        if(ltval.gt.0)then
          call drw3tx(min(siztxt(ptbut),larg/(ltval+1),0.6),0.,0)
cx          call ctrtxt(0.5,0.5)
cx          call txtsrn(tval(1:ltval),ltval
cx     +                 ,xycm(1,ptbut)+larg/2.
cx     +                 ,xycm(3,ptbut)+hs/2. )
          xycmb(4)=xycmb(3)+hs
          call drintx(ptbut,xycmb,tval(1:ltval))  
        endif
        call ctrtxt(0.,0.)
        return
4     continue ! curseur angulaire vertical
        ls=proptx*larg   ! largeur zone texte vertical 
        hs=propty*haut   ! hauteur zone texte ou valeur horizontal
        hc=haut-hs  ! hauteur dans la quelle on va mettre le cadran 
        h=min(hc,larg-ls)/8.    ! hauteur des graduations: on coupe le bouton a proptx 
c       effacement de l'aiguille
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        sinus =sin( angles(1,ptbut)+prop*angles(2,ptbut))
        cosinu=cos( angles(1,ptbut)+prop*angles(2,ptbut))
        posx=centre(1,ptbut)+rayon(ptbut)*cosinu
        posy=centre(2,ptbut)+rayon(ptbut)*sinus
        call needle(posx,posy,hg,ptbut)
c       effacement de la zone de la valeur
        call debfac(0)
         call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
        call finfac
        call ligh3(-1,-1,coltxt) ! couleur de trace 
c       retrace le contour efface
        call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
c       affichage de l'aiguille
        valgra(ptbut)=min(max(val,minmax(1,ptbut)),minmax(2,ptbut))
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        sinus =sin( angles(1,ptbut)+prop*angles(2,ptbut))
        cosinu=cos( angles(1,ptbut)+prop*angles(2,ptbut))
        posx=centre(1,ptbut)+rayon(ptbut)*cosinu
        posy=centre(2,ptbut)+rayon(ptbut)*sinus
        call needle(posx,posy,hg,ptbut)
c       impression de la valeur
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
        if(ltval.gt.0)then
          call drw3tx(min(siztxt(ptbut),larg/(ltval+1),0.6),0.,0)
cx          call ctrtxt(0.5,0.5)
cx          call txtsrn(tval(1:ltval),ltval
cx     +                 ,xycm(1,ptbut)+larg/2.
cx     +                 ,xycm(3,ptbut)+hs/2. )
          xycmb(4)=xycmb(3)+hs
          call drintx(ptbut,xycmb,tval(1:ltval))  
        endif
        call ctrtxt(0.,0.)
        return

5     continue ! curseur a valeur digital
        hs=0.5*haut ! hauteur zone texte ou valeur
c       effacement de la zone de la valeur
        call debfac(0)
         call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
        call finfac
        call ligh3(-1,-1,coltxt)    ! couleur de trace 
c       retrace le contour efface
        call drect(xycm(1,ptbut),xycm(3,ptbut),larg,hs)
        valgra(ptbut)=min(max(val,minmax(1,ptbut)),minmax(2,ptbut))
c       impression de la valeur
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
        if(ltval.gt.0)then
          call drw3tx(min(siztxt(ptbut),larg/(ltval+1),0.6),0.,0)
cx          call ctrtxt(0.5,0.5)
cx          call txtsrn(tval(1:ltval),ltval
cx     +                 ,xycm(1,ptbut)+larg/2.
cx     +                 ,xycm(3,ptbut)+hs/2. )
          xycmb(4)=xycmb(3)+hs
          call drintx(ptbut,xycmb,tval(1:ltval))  
        endif
        call ctrtxt(0.,0.)
        return
      end
