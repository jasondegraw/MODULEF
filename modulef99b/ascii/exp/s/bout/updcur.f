      subroutine updcur(ptbut,xcm,ycm)
      integer ptbut
      real xcm,ycm
c     mise a jour du curseur de type "curs"  par un clique
c     en in:
c       ptbut = pointeur sur le bouton
c       xcm,ycm  position du clique en cm.
       include 'boutons.ins'
c ======================================================================
      real prop,val,hs,haut,larg
      real dx,dy,ang

      goto(1,1,2,3,4,5),appear(ptbut)+1
1     continue ! apparence =0 ou apparence =1 
        larg=xycm(2,ptbut)-xycm(1,ptbut)
        prop=(xcm-xycm(1,ptbut)) / larg
        val=minmax(1,ptbut)
     +             +prop*(minmax(2,ptbut)-minmax(1,ptbut))
        call valcur(ptbut,val)
        return
2     continue ! apparence =2 
        haut=xycm(4,ptbut)-xycm(3,ptbut)
        hs=propty*haut
        prop=(ycm-xycm(3,ptbut)-hs) / (haut-hs)
        val=minmax(1,ptbut)
     +             +prop*(minmax(2,ptbut)-minmax(1,ptbut))
        call valcur(ptbut,val)
        return
3     continue ! curseur angulaire horizontal
4     continue ! curseur angulaire vertical
        dx=xcm-centre(1,ptbut)
        dy=ycm-centre(2,ptbut)
        if(dy.ne.0..and.dx.ne.0.)then
          ang=atan2(dy,dx)
        else
          ang=0.
        endif
        if(ang.lt.0.)ang=ang+2.*pi
        if(ang-angles(1,ptbut).lt.0.)then
          ang=ang+2.*pi
        endif
        prop=(ang-angles(1,ptbut))/angles(2,ptbut)
        val=minmax(1,ptbut)
     +             +prop*(minmax(2,ptbut)-minmax(1,ptbut))
        call valcur(ptbut,val)
        return
5     continue ! curseur a valeur digital
        return
      end


