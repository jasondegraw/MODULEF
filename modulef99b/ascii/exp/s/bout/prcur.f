      subroutine prcur(ptbut)
      integer ptbut
c     preparation d'un bouton de type "curs" 
c     en in:
c       ptbut = pointeur sur bouton
       include 'boutons.ins'
      external prsztx
      real prsztx
c ======================================================================
      real haut,larg,hs,hc,ls,szt
      real a1,a2,homx,homy,ox,oy,minx,miny,maxx,maxy

      haut=xycm(4,ptbut)-xycm(3,ptbut)
      larg=xycm(2,ptbut)-xycm(1,ptbut)
      goto(1,1,2,3,4,5),appear(ptbut)+1
1     continue ! apparence =0 ou apparence =1 
        hs=propty*haut ! hauteur zone texte ou valeur horizontal
        nbline(ptbut)=0
        szt=prsztx(item(ptbut),litem(ptbut),nbline(ptbut)
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut),xycm(3,ptbut)+hs)
        siztxt(ptbut)=min(siztxt(ptbut),szt)
        return  

2     continue ! apparence =2 
        hs=propty*haut ! hauteur zone texte ou valeur horizontal
        ls=proptx*larg ! largeur de la separation grad/text vertical 
        nbline(ptbut)=0
        szt=prsztx(item(ptbut),litem(ptbut),nbline(ptbut)
     +                 ,xycm(1,ptbut),xycm(1,ptbut)+2.*ls
     +                 ,xycm(3,ptbut)+hs,xycm(4,ptbut))

        siztxt(ptbut)=min(siztxt(ptbut),szt)
        return  

3     continue ! curseur angulaire horizontal
        hs=propty*haut ! hauteur zone texte ou valeur horizontal
        nbline(ptbut)=0 
        szt=prsztx(item(ptbut),litem(ptbut),nbline(ptbut)
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut),xycm(3,ptbut)+hs)
        siztxt(ptbut)=min(siztxt(ptbut),szt)
        hc=haut-2.*hs ! hauteur dans la quelle on va mettre le cadran 
c       extremas en coordonnees locales avec un rayon de 1
        a1=angles(1,ptbut)
        a2=a1+angles(2,ptbut)
        if((a1.le.pi/2..and.pi/2..le.a2).or.(a2.ge.2.*pi+pi/2.))then
          maxy=1.
        else
          maxy=max(0.,max(sin(a1),sin(a2)))
        endif
        if((a1.le.3.*pi/2..and.3.*pi/2..le.a2).or.(a2.ge.7.*pi/2.))then
          miny=-1.
        else
          miny=min(0.,min(sin(a1),sin(a2)))
        endif
        if(2.*pi.le.a2)then
          maxx=1.
        else
          maxx=max(0.,max(cos(a1),cos(a2)))
        endif
        if((a1.le.pi.and.pi.le.a2).or.(a2.ge.2.*pi+pi))then
          minx=-1.
        else
          minx=min(0.,min(cos(a1),cos(a2)))
        endif
c        on met l'origine au milieu des max
         ox=(minx+maxx)/2.
         oy=(miny+maxy)/2.
c       calcul de l'homothetie qui passe des minx,maxx,miny,maxy au carre de cote larg,hc/2.
        homx=(larg-2.*hc/8.)/(maxx-minx)
        homy=(6.*hc/8.)/(maxy-miny)
        rayon(ptbut)=min(homx,homy)  ! le rayon mesure l'homothetie choisie 
        centre(1,ptbut)=xycm(1,ptbut)+larg/2. -ox*rayon(ptbut)
        centre(2,ptbut)=xycm(3,ptbut)+2.*hs+hc/2.-oy*rayon(ptbut)
        return   

4     continue ! curseur angulaire vertical
        ls=proptx*larg   ! largeur zone texte vertical 
        hs=propty*haut   ! hauteur zone texte ou valeur horizontal
        nbline(ptbut)=0
        szt=prsztx(item(ptbut),litem(ptbut),nbline(ptbut)
     +                 ,xycm(1,ptbut),xycm(1,ptbut)+ls
     +                 ,xycm(3,ptbut)+hs,xycm(4,ptbut))
        siztxt(ptbut)=min(siztxt(ptbut),szt)
c       extremas en coordonnees locales avec un rayon de 1
        a1=angles(1,ptbut)
        a2=a1+angles(2,ptbut)
        if((a1.le.pi/2..and.pi/2..le.a2).or.(a2.ge.2.*pi+pi/2.))then
          maxy=1.
        else
          maxy=max(0.,max(sin(a1),sin(a2)))
        endif
        if((a1.le.3.*pi/2..and.3.*pi/2..le.a2).or.(a2.ge.7.*pi/2.))then
          miny=-1.
        else
          miny=min(0.,min(sin(a1),sin(a2)))
        endif
        if(2.*pi.le.a2)then
          maxx=1.
        else
          maxx=max(0.,max(cos(a1),cos(a2)))
        endif
        if((a1.le.pi.and.pi.le.a2).or.(a2.ge.2.*pi+pi))then
          minx=-1.
        else
          minx=min(0.,min(cos(a1),cos(a2)))
        endif
c        on met l'origine au milieu des max
         ox=(minx+maxx)/2.
         oy=(miny+maxy)/2.
c       calcul de l'homothetie qui passe des minx,maxx,miny,maxy au carre de cote larg-ls,haut-hs
        hc=haut-hs
        homx=(larg-ls-2.*hc/8.)/(maxx-minx)
        homy=(6.*hc/8.)/(maxy-miny)
        rayon(ptbut)=min(homx,homy)  ! le rayon mesure l'homothetie choisie 
        centre(1,ptbut)=xycm(1,ptbut)+ls+(larg-ls)/2.
     +                          -ox*rayon(ptbut)
        centre(2,ptbut)=xycm(3,ptbut)+hs+hc/2.
     +                          -oy*rayon(ptbut)
        return

5     continue ! curseur a valeur digital
        hs=0.5*haut ! hauteur zone texte ou valeur horizontal
        nbline(ptbut)=0
        szt=prsztx(item(ptbut),litem(ptbut),nbline(ptbut)
     +                 ,xycm(1,ptbut),xycm(2,ptbut)
     +                 ,xycm(3,ptbut),xycm(3,ptbut)+hs)
        siztxt(ptbut)=min(siztxt(ptbut),szt)
        return
      end
