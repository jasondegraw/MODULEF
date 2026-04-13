      subroutine afcur(ptbut)
      integer ptbut
c     affiche un bouton de type "curs" 
c     en in:
c       ptbut = pointeur sur le bouton
       include 'boutons.ins'
c ======================================================================
      integer colfnd,coltxt,i,j
      real h,hh,posx,posy,hg,posxx,posyy,prop,haut,larg,eps
      real hs,eg,esg,ls,sinus,cosinu,hc,xycmb(4)
      character*32 tmin,tmax,tval
      integer ltmin,ltmax,ltval,nbsgs
c     ici: appear =  0    curseur horizontal avec aiguille triangulaire
c          appear =  1    curseur horizontal avec aiguille rectangulaire
c          appear =  2    curseur vertical   avec aiguille rectangulaire
c          appear =  3    curseur angulaire texte horizontal  
c          appear =  4    curseur angulaire texte vertical
c          appear =  5    curseur a valeur digitale + texte horizontal

      if(.not.affic(ptbut))return
      call clip(.false.)
      call colbut(ptbut,colfnd,coltxt)
      call debfac(0)
        call thick(mince) 
        call drwrec(ptbut,colfnd)
      call finfac
c      call update
      call thick(mince) 
      if(desbut(ptbut))then
        call draw3(0) ! trait continu 
      else
        call draw3(2) ! trait pointille 
      endif
      call drwrec(ptbut,coltxt)
      haut=xycm(4,ptbut)-xycm(3,ptbut) ! hauteur du bouton 
      larg=xycm(2,ptbut)-xycm(1,ptbut) ! largeur du bouton 
      do i=1,4
        xycmb(i)=xycm(i,ptbut)
      enddo 
      call ligh3(-1,-1,coltxt)
      call ctrtxt(0.,0.)     
cx      eps=1.e-3*max(abs(minmax(1,ptbut)),abs(minmax(2,ptbut)) )
cx      eps=eps/(5.*nbgrad(ptbut))
      eps=2.e-3/(abs(minmax(1,ptbut))+abs(minmax(2,ptbut)))

      goto(1,1,2,3,4,5),appear(ptbut)+1

1     continue ! apparence =0 ou apparence =1 
        hs=propty*haut ! hauteur zone texte ou valeur horizontal
c       trace de la separation de la valeur avec le reste
        call linsrn(xycm(1,ptbut),xycm(3,ptbut)+hs
     +             ,xycm(2,ptbut),xycm(3,ptbut)+hs)
        h=rh*haut*(1.-2.*propty)! hauteur des graduations 
        hh=h/2.                 ! hauteur des sous graduations       
        hg=(1.-rh)*haut*(1.-2.*propty) ! demi hauteur de l'aiguille 
        eg=larg/nbgrad(ptbut)   ! ecart  des graduations 
        nbsgs=nbsg
11      continue
        esg=eg/nbsgs             ! ecart  des sous graduations 
        if(esg.lt.0.08)then !si ecart entre sous graduations < 0.8 mm.
          nbsgs=nbsgs/2.5   ! fait la sequence 5 2 0 
          if(nbsgs.gt.0)goto 11
        endif
c       trait separant le curseur des graduations 
        call linsrn(xycm(1,ptbut),xycm(4,ptbut)-hg
     +             ,xycm(2,ptbut),xycm(4,ptbut)-hg )
        do i=0,nbgrad(ptbut)-1
          posx=xycm(1,ptbut)+eg*i
          posy=xycm(3,ptbut)+2.*hs
          call linsrn(posx,posy,posx,posy+h)
          do j=1,nbsgs-1
            posxx=posx+esg*j
            posyy=posy+h
            call linsrn(posxx,posyy,posxx,posyy-hh)
          enddo
        enddo
c       texte du bouton
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
c       impression du texte
        if(litem(ptbut).gt.0)then
          call txtbut(ptbut,item(ptbut)(1:litem(ptbut))
     +                 ,litem(ptbut) 
     +                 ,xycm(1,ptbut), xycm(2,ptbut)
     +                 ,xycm(3,ptbut)+hs+(intrlg-1.)*siztxt(ptbut)
     +                 ,xycm(3,ptbut)+2.*hs)
        endif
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
c       trace de l'aiguille
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        posx=xycm(1,ptbut)+ prop*larg
        posy=xycm(4,ptbut)
        call needle(posx,posy,hg,ptbut)
c       valeur des graduations
        call encod(dble(minmax(1,ptbut)),dble(eps),tmin,ltmin)
        call encod(dble(minmax(2,ptbut)),dble(eps),tmax,ltmax)
        posx=xycm(1,ptbut)
        posy=xycm(3,ptbut)+2.*hs
        if(ltmin.gt.0)then
          call ctrtxt(0.,1.)
          call txtsrn(tmin(1:ltmin),ltmin,posx,posy)
        endif
        if(ltmax.gt.0)then
          posx=xycm(2,ptbut)
          call ctrtxt(1.,1.)     
          call txtsrn(tmax(1:ltmax),ltmax,posx,posy)
        endif
        call ctrtxt(0.,0.)     
        return

2     continue ! apparence =2 
        ls=proptx*larg   ! largeur zone texte vertical 
        hs=propty*haut   ! hauteur zone texte ou valeur horizontal
c       trace de la separation de la valeur avec le reste
        call linsrn(xycm(1,ptbut),xycm(3,ptbut)+hs
     +             ,xycm(2,ptbut),xycm(3,ptbut)+hs)
        h=rh*(larg-2.*ls)       ! longueur des graduations
        hh=h/2.                 ! longueur des sous graduations       
        hg=(1.-rh)*(larg-2.*ls) ! demi  hauteur de l'aiguille 
        eg=(haut-hs)/nbgrad(ptbut)   ! ecart  des graduations 
        nbsgs=nbsg
12      continue
        esg=eg/nbsgs             ! ecart  des sous graduations 
        if(esg.lt.0.08)then !si ecart entre sous graduations < 0.8 mm.
          nbsgs=nbsgs/2.5   ! fait la sequence 5 2 0 
          if(nbsgs.gt.0)goto 12
        endif
c       trait separant le curseur des graduations 
        call linsrn(xycm(2,ptbut)-hg,xycm(3,ptbut)+hs
     +             ,xycm(2,ptbut)-hg,xycm(4,ptbut))
        do i=0,nbgrad(ptbut)-1
          posx=xycm(1,ptbut)+2.*ls
          posy=xycm(3,ptbut)+eg*i+hs
          call linsrn(posx,posy,posx+h,posy)
          do j=1,nbsgs-1
c            posxx=posx
            posyy=posy+esg*j
c            call linsrn(posxx,posyy,posxx+hh,posyy)
            posxx=xycm(2,ptbut)-hg
            call linsrn(posxx,posyy,posxx-hh,posyy)
          enddo
        enddo
c     texte du bouton
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
c       impression du texte
        if(litem(ptbut).gt.0)then
          call txtbut(ptbut,item(ptbut)(1:litem(ptbut))
     +                 ,litem(ptbut) 
     +                 ,xycm(1,ptbut),xycm(1,ptbut)+2.*ls
     +                 ,xycm(3,ptbut)+hs,xycm(4,ptbut))
        endif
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
c       trace de l'aiguille
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        posx=xycm(2,ptbut)
        posy=xycm(3,ptbut)+ prop*(haut-hs) +hs
        call needle(posx,posy,hg,ptbut)
c       valeur des graduations
        call encod(dble(minmax(1,ptbut)),dble(eps),tmin,ltmin)
        call encod(dble(minmax(2,ptbut)),dble(eps),tmax,ltmax)
        posx=xycm(1,ptbut)+2.*ls
        posy=xycm(3,ptbut)+hs
        if(ltmin.gt.0)then
          call ctrtxt(1.,0.)
          call txtsrn(tmin(1:ltmin),ltmin,posx,posy)
        endif
        if(ltmax.gt.0)then
          posy=xycm(4,ptbut)
          call ctrtxt(1.,1.)     
          call txtsrn(tmax(1:ltmax),ltmax,posx,posy)
        endif
        call ctrtxt(0.,0.)     
        return

3     continue ! curseur angulaire horizontal
        hs=propty*haut ! hauteur zone texte ou valeur horizontal
cx        call linsrn(xycm(1,ptbut),xycm(3,ptbut)+2.*hs 
cx     +             ,xycm(2,ptbut),xycm(3,ptbut)+2.*hs)
c       trace de la separation de la valeur avec le reste
        call linsrn(xycm(1,ptbut),xycm(3,ptbut)+hs
     +             ,xycm(2,ptbut),xycm(3,ptbut)+hs)
        hc=haut*(1.-2.*propty) ! hauteur dans la quelle on va mettre le cadran 
        h=min(hc,larg)/8.  ! hauteur des graduations 
        hh=h/2.            ! hauteur des sous graduations       
        eg=angles(2,ptbut)/nbgrad(ptbut)   ! ecart angulaire  des graduations 
        nbsgs=nbsg
13      continue
        esg=eg/nbsgs             ! ecart angulaire  des sous graduations 
        if(esg*rayon(ptbut).lt.0.08)then !si ecart entre sous graduations < 0.8 mm.
          nbsgs=nbsgs/2.5   ! fait la sequence 5 2 0 
          if(nbsgs.gt.0)goto 13
        endif
        do i=0,nbgrad(ptbut)-1
          sinus =sin(angles(1,ptbut)+eg*i)
          cosinu=cos(angles(1,ptbut)+eg*i)
          posx=centre(1,ptbut)+rayon(ptbut)*cosinu
          posy=centre(2,ptbut)+rayon(ptbut)*sinus
          call linsrn(posx,posy,posx+h*cosinu,posy+h*sinus)
          do j=1,nbsgs-1
            sinus =sin(angles(1,ptbut)+eg*i+esg*j)
            cosinu=cos(angles(1,ptbut)+eg*i+esg*j)
            posxx=centre(1,ptbut)+rayon(ptbut)*cosinu
            posyy=centre(2,ptbut)+rayon(ptbut)*sinus
            call linsrn(posxx,posyy,posxx+hh*cosinu,posyy+hh*sinus)
          enddo
        enddo
c       trace la derniere graduation
        sinus =sin(angles(1,ptbut)+angles(2,ptbut))
        cosinu=cos(angles(1,ptbut)+angles(2,ptbut))
        call linsrn(centre(1,ptbut)+rayon(ptbut)*cosinu
     +             ,centre(2,ptbut)+rayon(ptbut)*sinus
     +             ,centre(1,ptbut)+(rayon(ptbut)+h)*cosinu
     +             ,centre(2,ptbut)+(rayon(ptbut)+h)*sinus)
c       texte du bouton
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
c       impression du texte
        if(litem(ptbut).gt.0)then
          call txtbut(ptbut,item(ptbut)(1:litem(ptbut))
     +                 ,litem(ptbut) 
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut)+hs,xycm(3,ptbut)+2.*hs)
        endif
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
c       trace de l'aiguille
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        sinus =sin( angles(1,ptbut)+prop*angles(2,ptbut))
        cosinu=cos( angles(1,ptbut)+prop*angles(2,ptbut))
        posx=centre(1,ptbut)+rayon(ptbut)*cosinu
        posy=centre(2,ptbut)+rayon(ptbut)*sinus
        call needle(posx,posy,hg,ptbut)
c       valeur des graduations
        call encod(dble(minmax(1,ptbut)),dble(eps),tmin,ltmin)
        call encod(dble(minmax(2,ptbut)),dble(eps),tmax,ltmax)
        if(ltmin.gt.0)then
          cosinu=cos(angles(1,ptbut))
          sinus =sin(angles(1,ptbut))
          posx=centre(1,ptbut)+(rayon(ptbut)+h)*cosinu
          posy=centre(2,ptbut)+(rayon(ptbut)+h)*sinus
          call ctrcur(angles(1,ptbut))
          call txtsrn(tmin(1:ltmin),ltmin,posx,posy)
        endif
        if(ltmax.gt.0)then
          cosinu=cos(angles(1,ptbut)+angles(2,ptbut))
          sinus =sin(angles(1,ptbut)+angles(2,ptbut))
          posx=centre(1,ptbut)+(rayon(ptbut)+h)*cosinu
          posy=centre(2,ptbut)+(rayon(ptbut)+h)*sinus
          call ctrcur(angles(1,ptbut)+angles(2,ptbut))
          call txtsrn(tmax(1:ltmax),ltmax,posx,posy)
        endif
        call ctrtxt(0.,0.)     
        return

4     continue ! curseur angulaire vertical
        ls=proptx*larg   ! largeur zone texte vertical 
        hs=propty*haut   ! hauteur zone texte ou valeur horizontal
cx        call linsrn(xycm(1,ptbut)+ls,xycm(3,ptbut)+hs
cx     +             ,xycm(1,ptbut)+ls,xycm(4,ptbut))
c       trace de la separation de la valeur avec le reste
        call linsrn(xycm(1,ptbut),xycm(3,ptbut)+hs
     +             ,xycm(2,ptbut),xycm(3,ptbut)+hs)
        hc=haut-hs  ! hauteur dans la quelle on va mettre le cadran 
        h=min(hc,larg-ls)/8.    ! hauteur des graduations 
        hh=h/2.                 ! hauteur des sous graduations       
        eg=angles(2,ptbut)/nbgrad(ptbut)   ! ecart angulaire  des graduations 
        nbsgs=nbsg
14      continue
        esg=eg/nbsgs             ! ecart angulaire des sous graduations 
        if(esg*rayon(ptbut).lt.0.08)then !si ecart entre sous graduations < 0.8 mm.
          nbsgs=nbsgs/2.5   ! fait la sequence 5 2 0 
          if(nbsgs.gt.0)goto 14
        endif
        do i=0,nbgrad(ptbut)-1
          sinus =sin(angles(1,ptbut)+eg*i)
          cosinu=cos(angles(1,ptbut)+eg*i)
          posx=centre(1,ptbut)+rayon(ptbut)*cosinu
          posy=centre(2,ptbut)+rayon(ptbut)*sinus
          call linsrn(posx,posy,posx+h*cosinu,posy+h*sinus)
          do j=1,nbsgs-1
            sinus =sin(angles(1,ptbut)+eg*i+esg*j)
            cosinu=cos(angles(1,ptbut)+eg*i+esg*j)
            posxx=centre(1,ptbut)+rayon(ptbut)*cosinu
            posyy=centre(2,ptbut)+rayon(ptbut)*sinus
            call linsrn(posxx,posyy,posxx+hh*cosinu,posyy+hh*sinus)
          enddo
        enddo
c       trace la derniere graduation
        sinus =sin(angles(1,ptbut)+angles(2,ptbut))
        cosinu=cos(angles(1,ptbut)+angles(2,ptbut))
        call linsrn(centre(1,ptbut)+rayon(ptbut)*cosinu
     +             ,centre(2,ptbut)+rayon(ptbut)*sinus
     +             ,centre(1,ptbut)+(rayon(ptbut)+h)*cosinu
     +             ,centre(2,ptbut)+(rayon(ptbut)+h)*sinus)
c     texte du bouton
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
c       impression du texte
        if(litem(ptbut).gt.0)then
          call txtbut(ptbut,item(ptbut)(1:litem(ptbut))
     +                 ,litem(ptbut) 
     +                 ,xycm(1,ptbut),xycm(1,ptbut)+ls
     +                 ,xycm(3,ptbut)+hs,xycm(4,ptbut))
        endif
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
c       trace de l'aiguille
        prop= (valgra(ptbut)-minmax(1,ptbut))/
     +      (minmax(2,ptbut)-minmax(1,ptbut))
        sinus =sin( angles(1,ptbut)+prop*angles(2,ptbut))
        cosinu=cos( angles(1,ptbut)+prop*angles(2,ptbut))
        posx=centre(1,ptbut)+rayon(ptbut)*cosinu
        posy=centre(2,ptbut)+rayon(ptbut)*sinus
        call needle(posx,posy,hg,ptbut)
c       valeur des graduations
        call encod(dble(minmax(1,ptbut)),dble(eps),tmin,ltmin)
        call encod(dble(minmax(2,ptbut)),dble(eps),tmax,ltmax)
        if(ltmin.gt.0)then
          cosinu=cos(angles(1,ptbut))
          sinus =sin(angles(1,ptbut))
          posx=centre(1,ptbut)+(rayon(ptbut)+h)*cosinu
          posy=centre(2,ptbut)+(rayon(ptbut)+h)*sinus
          call ctrcur(angles(1,ptbut))
          call txtsrn(tmin(1:ltmin),ltmin,posx,posy)
        endif
        if(ltmax.gt.0)then
          cosinu=cos(angles(1,ptbut)+angles(2,ptbut))
          sinus =sin(angles(1,ptbut)+angles(2,ptbut))
          posx=centre(1,ptbut)+(rayon(ptbut)+h)*cosinu
          posy=centre(2,ptbut)+(rayon(ptbut)+h)*sinus
          call ctrcur(angles(1,ptbut)+angles(2,ptbut))
          call txtsrn(tmax(1:ltmax),ltmax,posx,posy)
        endif
        call ctrtxt(0.,0.)     
        return

5     continue ! curseur digital 
        hs=0.5*haut ! valeur horizontal
c       trace de la separation de la valeur avec le reste
        call linsrn(xycm(1,ptbut),xycm(3,ptbut)+hs
     +             ,xycm(2,ptbut),xycm(3,ptbut)+hs)
c       texte du bouton
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
c       impression du texte
        if(litem(ptbut).gt.0)then
          call txtbut(ptbut,item(ptbut)(1:litem(ptbut))
     +                 ,litem(ptbut) 
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut)+hs,xycm(3,ptbut)+2.*hs)
        endif
c       impression de la valeur
        call encod(dble(valgra(ptbut)),dble(eps),tval,ltval)
        if(ltval.gt.0)then
          call drw3tx(min(siztxt(ptbut),larg/(ltval+1),0.6),0.,0)
cx          call ctrtxt(0.5,0.5)
cx          call txtsrn(tval(1:ltval),ltval
cx     +                 ,xycm(1,ptbut)+larg/2.
cx     +                 ,xycm(3,ptbut)+hs/2. )
cx          call ctrtxt(0.,0.)     
          xycmb(4)=xycmb(3)+hs
          call drintx(ptbut,xycmb,tval(1:ltval))  
        endif
        call ctrtxt(0.,0.)     
        return
      end
