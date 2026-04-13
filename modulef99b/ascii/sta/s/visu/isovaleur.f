      subroutine isovaleur(ptbut,x1,y1)
      real x1,y1    !  en c.m.
      integer ptbut
      include 'td2d.ins'
      include 'td2d_ecran.ftn_ins'
c ======================================================================
      integer typbt,icod,lcod,litm,rflxx
      character*132 cod,itm
      logical onof,desbt,afic
      real valgr
      integer i,k,fmark2

      if(fmark.le.0)then
        call instxt(outfil,
     +  'ERREUR: ISOVALEUR: PAS DE FENETRE MARQUEE: ABANDON')           #FR
c    +  'ERREUR: ISOVALUES: NO MARKED WINDOW: WE LEAVE')                #GB
        call afftxt(outfil)
        call dring
        return
      endif
      call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
     +             ,onof,desbt,afic,rflxx)
c      print*,'   CODE DU BOUTON  :"',cod(1:lcod),'"  icod=',icod
      if(icod.eq.ecran_iso)then ! ecran iso 
c       on empile les coordonnees du point x1,y1
        ptiso=min(mxsktx,ptiso+1)
        stkiso(1,ptiso)=x1
        stkiso(2,ptiso)=y1
      elseif(icod.eq.copier_iso)then
        call instxt(outfil,
     +  'Montrer la fenetre sur la quelle on va copier la description'  #FR
     +  // ' des isovaleurs')                                           #FR
c    +  'Pick the window on witch we shall copy the description'        #GB
c    +  // ' of the isovalues')                                         #GB
       call instxt(outfil,'NE LA "MARQUEZ" PAS S.V.P.!!!')              #FR
c      call instxt(outfil,'DO NOT MARK IT PLEASE.!!!')                  #GB
       call afftxt(outfil)
      elseif(icod.eq.screen)then
        call clique_fen(x1,y1)
        if(lev.eq.0)then
          call instxt(outfil,
     +     'ISOVALEURS: Vous n''avez pas montre une fenetre!')          #FR
c    +     'ISOVALEURS: You have not pick a window!')                   #GB
          call afftxt(outfil)
          call dring
          return
        endif
        fmark2=stkfen(lev)   ! fenetre but 
c        print*,'fenetre but:',fmark2,' initiale:',fmark
        call instxt(outfil,'On copie la description des isovaleurs sur' #FR
     +   // ' cette fenetre')                                           #FR
c       call instxt(outfil,'We copy the isovalue description'           #GB
c    +   // ' on that window')                                          #GB
        call afftxt(outfil)
        call copy_iso(fmark,fmark2)
        if(tracet.ne.0)then
          write(tracet,*)'mark',fmark2
          write(tracet,*)'with isovalue idem ',fmark
          write(tracet,*)'mark',fmark
        endif
      endif
      end

