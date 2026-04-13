      subroutine needle(posxx,posyy,hhg,ptbut)
      integer ptbut
      real posxx,posyy,hhg
c     trace l'aiguille des curseurs
c     en in :
c    posx,posy = position de l'aiguille
c      hg      = hauteur et largeur de l'aiguille
c      ptbut   = pointeur sur le "curs"
       include 'boutons.ins'
c ======================================================================
      real hg,hs,haut,posx,posy
      real coefhg,decaln
      parameter(coefhg=0.8)
      parameter(decaln=(1.-coefhg)/2.)

      goto(10,1,2,3,4,5),appear(ptbut)+1
10    continue ! apparence =0 
        call thick(mince)
        call debfac(0)
          hg=coefhg*hhg
          posx=posxx
          posy=posyy-decaln*hhg
          if(posx-hg/2..gt.xycm(1,ptbut))then ! il y a la place a gauche 
            if(posx+hg/2..lt.xycm(2,ptbut))then ! il y a de la place a droite 
              call linsrn(posx-hg/2., posy   , posx      , posy-hg)
              call linsrn(posx      , posy-hg, posx+hg/2., posy)
              call linsrn(posx+hg/2., posy    ,posx-hg/2., posy)
            else     ! pas de place a droite, on tronque 
              call linsrn(posx-hg/2., posy   , posx      , posy-hg)
              call linsrn(posx      , posy-hg, posx, posy)
              call linsrn(posx, posy    ,posx-hg/2., posy)
            endif
          else      ! pas de place a gauche , on tronque 
            call linsrn(posx, posy   , posx      , posy-hg)
            call linsrn(posx      , posy-hg, posx+hg/2., posy)
            call linsrn(posx+hg/2., posy    ,posx, posy)
          endif
        call finfac
        return

1     continue ! apparence =1 
        call thick(mince)
        call debfac(0)
          hg=coefhg*hhg
          posx=posxx
          posy=posyy-decaln*hhg
          if(minmax(1,ptbut).gt.minmax(2,ptbut))then
            call drect(xycm(2,ptbut),posy-hg
     +           ,posx-xycm(2,ptbut),hg)
          else
            call drect(xycm(1,ptbut),posy-hg
     +         ,posx-xycm(1,ptbut),hg)
          endif
        call finfac
        return

2     continue ! apparence =2 
        call thick(mince)
        call debfac(0)
          hg=coefhg*hhg
          posx=posxx-decaln*hhg
          posy=posyy
          if(minmax(1,ptbut).gt.minmax(2,ptbut))then
            call drect(posx,xycm(4,ptbut)
     +                 ,-hg,posy-xycm(4,ptbut))
          else
            haut=xycm(4,ptbut)-xycm(3,ptbut) ! hauteur du bouton 
            hs=propty*haut ! hauteur zone texte ou valeur horizontal
            call drect(posx,xycm(3,ptbut)+hs
     +                 ,-hg,posy-xycm(3,ptbut)-hs)
          endif
        call finfac
        return

3     continue ! curseur angulaire horizontal
        call thick(epais)
        call linsrn(centre(1,ptbut),centre(2,ptbut),posxx,posyy)
        call thick(mince) 
        return

4     continue ! curseur angulaire vertical
        call thick(epais)
        call linsrn(centre(1,ptbut),centre(2,ptbut),posxx,posyy)
        call thick(mince) 
        return

5     continue ! curseur a valeur digital
      return
      end
