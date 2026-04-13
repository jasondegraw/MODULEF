      subroutine getzop(typz,ctypc,ptf,px1,py1,px2,py2)
      character*1 typz   ! pour zoom  +  ou -
      logical ctypc  !  false -->coordonnees % fenetre   true -->coordonnees utilisateur
      integer ptf
      real px1,py1,px2,py2   
c     en in:
c        ctypc = false -->coordonnees % fenetre
c                true  -->coordonnees utilisateur
c        typz = '+' pour zoom +
c        typz = '-' pour zoom -
c        xx1,yy1,xx2,yy2    masque du zoom
c             ZOOM +  :
c      A partir du masque du zoom, on recalcule un nouveau point regarde
c      et un nouvel angle de vue pour ne voir plein ecran que la partie de l'image 3d
c      qui est dans le rectangle delimite par ce masque
c         ( C'est un grossissement )
c             ZOOM -  :
c      A partir du masque du zoom, on recalcule un nouveau point regarde
c      et un nouvel angle de vue pour voir tout ce qui etait vue dans la fentre
c       dans le rectangle delimite par  ce masque
c         ( C'est un rapetissement )
      include 'td2d.ins'
c ======================================================================
c      real xx1,yy1,xx2,yy2
      real x1,x2,y1,y2,xp,yp,zp,d,bbeta,dx,dy,dmx,dmy,petit
      real mat(4,4),mat1(4,4),vu(4),msq(4)
      integer i,dim,pto,ptoc
      data petit/0.01/
       
      x1=min(px1,px2)
      x2=max(px1,px2)
      y1=min(py1,py2)
      y2=max(py1,py2)
c      print*,'GETZOP typz=',typz,' ctypc=',ctypc
c     +       ,'  x1,x2,y1,y2=',x1,x2,y1,y2
      if(.not.ctypc)then ! coordonnees en % fenetre
        if(  x1.lt.0..or.x1.gt.1.
     +   .or.y1.lt.0..or.y1.gt.1.
     +   .or.x2.lt.0..or.x2.gt.1.
     +   .or.y2.lt.0..or.y2.gt.1. )then
          call instxt(outfil,
     +   'ZOOM '//typz//' ERREUR: points hors de la fenetre !')         #FR
c    +   'ZOOM '//typz//' ERREUR: points out side the window !')        #GB
          call afftxt(outfil)
          call dring
          return
        endif
        if(x2-x1.lt.petit.or.y2-y1.lt.petit)then
          call instxt(outfil,'Rectangle trop petit!')                   #FR
c         call instxt(outfil,'Too small square!')                       #GB
          call afftxt(outfil)
          print*,'GETZOP: x1,y1,x2,y2 =',x1,y1,x2,y2
          call dring
          return
        endif
      else  ! zoom coordonnees utilisateur
        if(x2-x1.eq.0.or.y2-y1.eq.0)then
          call instxt(outfil,'Rectangle nul!')                          #FR
c         call instxt(outfil,'Nul square!')                             #GB
          call afftxt(outfil)
          print*,'GETZOP: x1,y1,x2,y2 =',x1,y1,x2,y2
          call dring
          return
        endif
        print*,' x1,x2,y1,y2 ',x1,x2,y1,y2
        call qmsq(masque(1,ptf),f(1,ptf),msq)
        x1=  (x1-msq(1))/(msq(2)-msq(1))
        x2=  (x2-msq(1))/(msq(2)-msq(1))
        y1=  (y1-msq(3))/(msq(4)-msq(3))
        y2=  (y2-msq(3))/(msq(4)-msq(3))
      endif

      ptoc=ptocc(ptf)
      if(ptoc.le.0)then
        call instxt(outfil,'Il n''y a rien a voir dans la fenetre!')    #FR
c       call instxt(outfil,'Nothing to draw in that window!')           #GB
        call afftxt(outfil)
        call dring
        return
      endif
      pto=ptobj(ptoc)
      dim=dimfen(ptf)
      if(dim.eq.3.and.alpha(ptf).gt.0.)then
        dx=f(2,ptf)-f(1,ptf)
        dy=f(4,ptf)-f(3,ptf)
        bbeta=atan(dy/dx*tan(alpha(ptf)))
        x1=-tan(alpha(ptf))+2.*x1*tan(alpha(ptf)) ! x dans repere observateur 
        x2=-tan(alpha(ptf))+2.*x2*tan(alpha(ptf)) ! x dans repere observateur 
        y1=-tan(bbeta)+2.*y1*tan(bbeta)               ! y dans repere observateur 
        y2=-tan(bbeta)+2.*y2*tan(bbeta)               ! y dans repere observateur 
        xp=(x1+x2)/2.           !Centre du rectangle defini par l'utilisateur 
        yp=(y1+y2)/2.
        zp=-1.                  ! z=-1 dans le repere observateur   
c            Distance du point vu a l'observateur
        d=sqrt((pvu(1,ptf)-pobs(1,ptf))**2
     +        +(pvu(2,ptf)-pobs(2,ptf))**2
     +        +(pvu(3,ptf)-pobs(3,ptf))**2)
c            Calcul des matrices de changement de repere
        call matuni(mat)            ! Matrice unitee  
        call reperr(pobs(1,ptf),pobs(2,ptf),pobs(3,ptf)
     +           ,pvu(1,ptf),pvu(2,ptf),pvu(3,ptf)                                         
     +           ,verti(ptf),mat)
c       Ici mat transforme un point x,y,z du repere general 
c       en un point du repere observateur.
c       Mais on a rentre x1,y1 x2,y2 donc xp,yp,zp dans le repere observateur.
c       Pour passer de repere observateur au repere general, il faut l'inverse de mat.
        call invmat(mat,mat1)             ! Inverse de mat dans mat1.              
        vu(1)=(d*xp)/(xp**2+yp**2+zp**2) ! pvu dans le repere observateur: il est:
        vu(2)=(d*yp)/(xp**2+yp**2+zp**2) ! a une distance de d de l'observateur         
        vu(3)=(d*zp)/(xp**2+yp**2+zp**2) ! dans la direction pobs,pvu             
        vu(4)=1.                         ! On affecte vu(4) car coordonnees homogenes 
        call trsfo1(vu,mat1)      ! Changement de repere : du nouveau point regarde,
                                 ! on met pvu dans le repere general.            
        do i=1,3
          pvu(i,ptf)=vu(i)
        enddo
        if(typz.eq.'+')then
          alpha(ptf)=atan(0.5*abs(x1-x2)) ! Calcul du nouvel angle de regard       
        else
          alpha(ptf)=atan((tan(alpha(ptf))**2)/(0.5*abs(x1-x2))) ! Calcul du nouvel angle de regard       
        endif
      else ! case 2D ou projection orthogonale 
c       masque non deformant
        call qmsq(masque(1,ptf),f(1,ptf),msq)
        print*,'msq=',msq
        dmx=msq(2)-msq(1)
        dmy=msq(4)-msq(3)
        if(typz.eq.'+')then
          x1=msq(1)+dmx*x1
          x2=msq(1)+dmx*x2
          y1=msq(3)+dmy*y1
          y2=msq(3)+dmy*y2
        else
          dmx=dmx/(x2-x1)
          dmy=dmy/(y2-y1)
          x1=msq(1)-dmx*x1
          x2=msq(1)+dmx*x2
          y1=msq(3)-dmy*y1
          y2=msq(3)+dmy*y2
        endif
        masque(1,ptf)=x1
        masque(2,ptf)=x2
        masque(3,ptf)=y1
        masque(4,ptf)=y2
      endif

c      if(ctypc)print*,'GETZOP new masque=',(masque(i,ptf),i=1,4)

      if(dim.eq.3)then
c       mise a jour des curseur de visu3d
        call setvisu3d
      endif
      if(infile.eq.non)then  ! si interactif
c       re-affichage de la fenetre 
        call drwfen(ptf)
        call afffen(ptf)
      endif
      call savfen(1) ! sauve la fenetre 
      end
