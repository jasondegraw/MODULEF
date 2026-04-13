      subroutine pushxyz(prox,px1,py1)
      logical prox
      real px1,py1    !  en % ecran
c     prox =true si on prend le point du maillage le plus proche du designe
c                sinon on prend le point designe sur la face
c     empile les coordonnees trouvees
       include 'td2d.ins'
c ======================================================================
      real p0(4),p1(4),bbeta,mat(4,4),mat1(4,4),dx,dy
      real msq(4),xx1,yy1,xx2,yy2
      integer k,i,sav

c      print*,'pushxyz',prox,px1,py1
      if(fmark.le.0)then
        call instxt(outfil,
     +'ERREUR: PUSHXYZ: PAS DE FENETRE MARQUEE: ABANDON')               #FR
c    +'ERREUR: PUSHXYZ: NO WINDOW MARKED. WE LEAVE')                    #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(  px1.lt.0..or.px1.gt.1.
     + .or.py1.lt.0..or.py1.gt.1.  )then
        call instxt(outfil,
     + 'ERREUR: PUSHXYZ: POINTS HORS DE LA FENETRE MARQUEE!')           #FR
C    + 'ERREUR: PUSHXYZ: POINTS OUT OF THE MARKED WINDOW!')             #GB
        call afftxt(outfil)
        call dring
        return
      endif
         
      dx=f(2,fmark)-f(1,fmark)
      dy=f(4,fmark)-f(3,fmark)
      xx1=px1 !x  en relatif dans la fenetre
      yy1=py1 !y  en relatif dans la fenetre
      if(dimfen(fmark).eq.3)then
        if(alpha(fmark).eq.0.)then
c          masque non deformant   msq
          call qmsq(masque(1,fmark),f(1,fmark),msq)
          dx=0.5*(msq(2)-msq(1))
          dy=0.5*(msq(4)-msq(3))
          p1(1)=-dx+2.*xx1*dx ! x dans repere observateur 
          p1(2)=-dy+2.*yy1*dy ! y dans repere observateur 
          p1(3)=-1.                                ! z=-1 dans le repere observateur 
          p1(4)=1.                                 ! coordonnees homogenes
          p0(1)=p1(1)
          p0(2)=p1(2)
          p0(3)=0.
          p0(4)=1.                                 ! coordonnees homogenes
        else
          bbeta=atan(dy/dx*tan(alpha(fmark)))
          p1(1)=-tan(alpha(fmark))+2.*xx1*tan(alpha(fmark)) ! x dans repere observateur 
          p1(2)=-tan(bbeta)+2.*yy1*tan(bbeta)               ! y dans repere observateur 
          p1(3)=-1.                                        ! z=-1 dans le repere observateur 
          p1(4)=1.                                         ! coordonnees homogenes
          p0(1)=0.
          p0(2)=0.
          p0(3)=0.
          p0(4)=1.                                         ! coordonnees homogenes
        endif
c       dans le repere observateur, la droite passe par les points: p0  et  p1
c            Calcul des matrices de changement de repere
        call matuni(mat)            ! Matrice unitee  
        call reperr(pobs(1,fmark),pobs(2,fmark),pobs(3,fmark)
     +             ,pvu(1,fmark),pvu(2,fmark),pvu(3,fmark)                                         
     +             ,verti(fmark),mat)
c       Ici mat transforme un point x,y,z du repere general 
c       en un point du repere observateur.
c       Mais on a rentre p0 et p1 dans le repere observateur.
c       Pour passer de repere observateur au repere general, il faut l'inverse de mat.
        call invmat(mat,mat1)          ! Inverse de mat dans mat1.              
        call trsfo1(p0,mat1)      ! Changement de repere : -->  point p0 dans repere general
        call trsfo1(p1,mat1)      ! Changement de repere : -->  point p1 dans repere general
c       dans le repere general, la demi-droite va du point p0  vers le point  p1
c       il faut intersecter la demi-droite avec l'objet regarde pour trouver les coordonnees
c       du point designe ( on prend celui le plus proche de p0 )
c       equation de la demi-droite  p=p0+lamdba(p1-p0) ( on prend le lambda le plus petit)
c       on empile la demi droite ( 2 points ) 
        pskxyz =mod(pskxyz+1,mxsktx) 
        do k=1,3
          stkxyz(k,pskxyz)=p0(k)
c          stkxyz(k,pskxyz)=pobs(k,fmark)
        enddo
        pskxyz =mod(pskxyz+1,mxsktx) 
        do k=1,3
          stkxyz(k,pskxyz)=p1(k)
        enddo
        if(pskxyz.lt.6)then   ! il manque des points 
          return
        endif
c       on a rentre les 3 demi droites de designation
        if(prox)then
          affichage=proximite
        else
          affichage=designation
        endif
        do i=1,3
          do k=1,3
            stkxyz(k,mxsktx-i+1)=stkxyz(k,2*i-1)
     +                         +1.e+10*(stkxyz(k,2*i)-stkxyz(k,2*i-1))
          enddo
        enddo 
    
c       utilise les 3 premiers caracters de text pour savoir si on a trouver un point de designation
        text(1:3)='NNN'
        sav=qvoir(fmark)
        if(qvoir(fmark).ne.faces_cachees)qvoir(fmark)=faces_vues   ! pour la designation 
        call clip(.false.)
        call fentr2(f(1,fmark),f(2,fmark),f(3,fmark),f(4,fmark))
        call aff_3d(fmark,bbeta)    ! simulation de l'affichage 
c       au retour on trouve dans la pile stkxyz les 3 points d'intersection
        qvoir(fmark)=sav
      else   ! 2D 
c       masque non deformant  msq
        call qmsq(masque(1,fmark),f(1,fmark),msq)
c       on empile le point
        pskxyz =mod(pskxyz+1,mxsktx) 
        stkxyz(1,pskxyz)=msq(1)+(msq(2)-msq(1))*xx1
        stkxyz(2,pskxyz)=msq(3)+(msq(4)-msq(3))*yy1
        stkxyz(3,pskxyz)=0.
          
c        print*,'pushxyz stkxyz=',stkxyz(1,1),stkxyz(2,1)
c     +        ,' pskxyz=',pskxyz
c        print*,'               ',stkxyz(1,2),stkxyz(2,2)
c        print*,'               xx1=',xx1,' yy1=',yy1
c        
        if(pskxyz.lt.2)then  ! il manque un point 
          return
        endif
c       on a rentre les 2 points de designation
c       on met en premier le + a gauche
        if(stkxyz(1,1).gt.stkxyz(1,2))then
          xx2=stkxyz(1,1)
          stkxyz(1,1)=stkxyz(1,2)
          stkxyz(1,2)=xx2
          yy2=stkxyz(2,1)
          stkxyz(2,1)=stkxyz(2,2)
          stkxyz(2,2)=yy2
        endif
        if(prox)then
          affichage=proximite
        else
          affichage=designation
        endif
c       utilise les 3 premiers caracters de text pour savoir si on a trouver un point d'intersectionm
        text(1:3)='NNN'
        call clip(.false.)
        call fentr2(f(1,fmark),f(2,fmark),f(3,fmark),f(4,fmark))
        call aff_2d(fmark,bbeta) ! voir en 2D 
      endif
c     on laisse pskxyz a sa valeur ( 2 | 6 )
      affichage=oui ! affichage normal maintenant
      end
