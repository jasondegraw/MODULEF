      subroutine auto_fmark(ordre)
      integer ordre
c     defini observateur par defaut pour fenetre marquee
c     ordre = 0  on calcul tout par defaut
c     ordre = 1  on ne recalcul  pas pobs
c     ordre = 2  on ne recalcul  que le masque
       include 'td2d.ins'
c ======================================================================
      integer j,ptoc,pto,count
      real extr(2,3),rr
      real obsph(3)
           
c      print*,'AUTO_FMARK',ordre
      if(fmark.le.0)then
        call instxt(outfil,'ERREUR:AUTO_FMARK: pas de fenetre marquee') #FR
c       call instxt(outfil,'ERREUR:AUTO_FMARK: no marked window')       #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(ordre.ne.2)then
        alpha(fmark)=0.2
        verti(fmark)=3   ! vertical selon OZ 
      endif
      ptoc=ptocc(fmark)    ! pointeur sur occurence 
      do j=1,3
        extr(1,j)= infini
        extr(2,j)=-infini
      enddo
      count=0
1     continue
      if(ptoc.ne.0)then
        pto=ptobj(ptoc)   ! pointeur sur objet 
        if(pto.gt.0)then
          if(typage(pto).eq.topologie)then  ! extremes valables uniquement dans ces cas 
            do j=1,3
              extr(1,j)=min(extr(1,j),extrem(1,j,pto))
              extr(2,j)=max(extr(2,j),extrem(2,j,pto))
            enddo
            count=count+1   ! un extremas valables 
          endif
          ptoc=nxtocc(ptoc)
          goto 1
        endif
      endif
      do j=1,3
        if(extr(1,j).eq.infini)extr(1,j)=0.
        if(extr(2,j).eq.-infini)extr(2,j)=1.
      enddo
      if(count.gt.0)then  ! si extremas valables ==> masque,pvu,pobs  calculables
        if(dimfen(fmark).eq.3)then 
c         3d si pas de perspective
          rr=(extr(2,1)-extr(1,1))**2
     +      +(extr(2,2)-extr(1,2))**2
     +      +(extr(2,3)-extr(1,3))**2
          rr=0.5*sqrt(rr)
          masque(1,fmark)=-rr
          masque(2,fmark)=rr
          masque(3,fmark)=-rr
          masque(4,fmark)=rr
          masque(5,fmark)=rr/16384.   ! zmin
          masque(6,fmark)=1.e+16      ! zmax
cx          print*,'AUTO_FMARK zmin,zmax=',masque(5,fmark),masque(6,fmark)
cx     +          ,' rr=',rr
        else
c         masque en 2d
          masque(1,fmark)=extr(1,1)-0.05*(extr(2,1)-extr(1,1))
          masque(2,fmark)=extr(2,1)+0.05*(extr(2,1)-extr(1,1))
          masque(3,fmark)=extr(1,2)-0.05*(extr(2,2)-extr(1,2))
          masque(4,fmark)=extr(2,2)+0.05*(extr(2,2)-extr(1,2))
        endif
        if(ordre.ne.2)then
c         visu 3d
          do j=1,3
            pvu(j,fmark)=(extr(1,j)+extr(2,j))/2.
            if(ordre.eq.0.and.dimfen(fmark).eq.3)then
              pobs(j,fmark)=pvu(j,fmark) + 3.*(extr(2,j)-extr(1,j)) ! Observateur cartesien 
            endif                       
          enddo
          if(ordre.eq.0.and.dimfen(fmark).eq.3)then
            call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
            obsph(2)=pi/6.
            obsph(1)=pi/6.
            call sphcar(obsph,pvu(1,fmark),pobs(1,fmark),verti(fmark))   ! spherique ==>cartesienne 
          endif
        endif
      endif
      end
