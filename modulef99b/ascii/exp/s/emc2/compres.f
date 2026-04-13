      subroutine compres
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c     compress la bd en application construction
c
      integer top,buttom,i,pt
 
      if(typebd.ne.const)then
        return
      endif
 
c     pour les points, nbnode va servir de flag pour savoir si le point
c         appartient a une spline
      do 4 i=1,ptbd
        if(bd(0,i).eq.point)then
          nbnode(i)=nul
        endif
4     continue
 
c     recherche des point appartenant aux splines
      do 5 i=1,ptbd
        if(bd(0,i).eq.spline)then
          pt=bd(2,i)
6         continue
          if(pt.ne.nil)then
            nbnode(car(pt))=-i
            pt=cdr(pt)
            goto 6
          endif
        endif
5     continue
c     compression des elements
      buttom=1
      top=ptbd
1     continue
      if(top.gt.buttom)then
        if(bd(0,buttom).ne.vide)then
          buttom=buttom+1
          goto 1
        else
c         il y a une place vide en buttom (bas)
          if(bd(0,top).ne.vide)then
c            copier top ===> buttom
             do 99 i=0,5
               bd(i,buttom)=bd(i,top)
99           continue
             do 98 i=gauche,droit
               nuref (i,buttom)=nuref (i,top)
               nuref1(i,buttom)=nuref1(i,top)
               nuref2(i,buttom)=nuref2(i,top)
98           continue
             raison(buttom)=raison(top)
             fissur(buttom)=fissur(top)
             if(bd(0,top).eq.point.and.nbnode(top).lt.0)then
c              point flagger, on le chaine avec le point cree
               nbnode(top)=buttom
               nbnode(buttom)=nul
             else
               nbnode(buttom)=nbnode(top)
             endif
             bd(0,top)=vide
             top=top-1
             buttom=buttom+1
             goto 1
          else
            top=top-1
            goto 1
          endif
        endif
      endif
 
c     resolution des ref dans les splines
      do 7 i=1,ptbd
        if(bd(0,i).eq.spline)then
          pt=bd(2,i)
8         continue
          if(pt.ne.nil)then
            if(nbnode(car(pt)).gt.0)then
              car(pt)=nbnode(car(pt))
            endif
            pt=cdr(pt)
            goto 8
          endif
        endif
7     continue
 
c     recherche de la taille de la bd
      do 2 i=ptbd,1,-1
        if(bd(0,i).ne.vide)goto 3
2     continue
      i=0
3     continue
      ptbd=i
      finbd=i
      finbd3=i
      return
      end
