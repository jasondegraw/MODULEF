      subroutine reflxg(rflx,token,ptbut,xcm,ycm,x,y,car,texte,ltexte)
      integer rflx,ptbut,ltexte,token
      real xcm,ycm,x,y
      character*1 car
      character*(*) texte
c     REFLEXE de look 
c     en in:
c        rflex  = numero du reflexe a execute
c        token  = token rendu (generalement icode(ptbut) )
c         ptbut = pointeur sur bouton
c       xcm,ycm = coordonnees en cm. du clique
c           x,y = coordonnees relative au bouton clique
c           car = caracter du clique
c        texte  = texte eventuellement entre
c       ltexte  = nombre de caracter du texte 'texte'
c     en out:
c        token  = token rendu (generalement icode(ptbut) )
c        ptbut,xcm,ycm,x,y,texte,ltexte 
c      
      include 'td2d.ins'
      include 'key_board.ins'
      include 'yg_param.ins'
      external itrprt,helpp,longg
      integer itrprt,longg
      logical helpp
      external pticod
      integer pticod
c ======================================================================
      integer typbt,icod,lcod,litm,rflxx,i
      character*132 cod,itm
      logical onof,desbt,afic
      real valgr        
      character*64 nommn(8)
      integer lnommn(8),nmn,ptf
       
      litm=0
      lcod=0
      if(car.eq.redraw  )then
        print*,'REFLEXG: ON A CHANGE LA TAILLE DE L''ECRAN!!'           #FR
        print*,'REFLEXG: OU l''ECRAN A ETE OBSCURCI!!'                  #FR
        print*,'ON REAFFICHE TOUT!'                                     #FR
c       print*,'REFLEXG: SIZE SCREEN HAS CHANGED OR HAS BEEN OBSCURED!!'#GB
c       print*,'WE REFRESH ALL!'                                        #GB
        call dring
        call clean
        call szscrn(tecran(1),tecran(2),tecran(3),tecran(4))
        do i=1,level
          ptf=stkfen(i)
          if(etafen(ptf).eq.allume)then
            f(1,ptf)=ecran(1)+rf(1,ptf)*(ecran(2)-ecran(1))
            f(2,ptf)=ecran(1)+rf(2,ptf)*(ecran(2)-ecran(1))
            f(3,ptf)=ecran(3)+rf(3,ptf)*(ecran(4)-ecran(3))
            f(4,ptf)=ecran(3)+rf(4,ptf)*(ecran(4)-ecran(3))
          endif
        enddo
        call modif_ecran
        nmn=8
        call inqstk('fmenus',nommn,lnommn,nmn) ! sauve les menus de la fenetre 'fmenus' 
        do i=1,nmn  ! on refait la pile pour la fenetre 'fmenus' sauf le menu 'menus'
          print*,i,'push menu "',nommn(i)(1:lnommn(i)),'"'
          call pushmn(nommn(i)(1:lnommn(i)))   ! car il est deja empile par modif_ecran
          call ini_menus
        enddo
c       affiche toute les fenetres
        call cleare(ptecran)  ! met l'ecran dans sa couleur de fond
        do i=1,level
          ptf=stkfen(i)
          if(etafen(ptf).eq.allume)then
            call qcoiso(ptf)
            call drwfen(ptf)
            call afffen(ptf)
          endif
        enddo
        call dsplay(0)
      endif
10000 continue

      call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
     +             ,onof,desbt,afic,rflxx)
cx      print*,'REFLXG: rflx=',rflx
cx      print*,'       token=',token
cx      print*,'       ptbut=',ptbut
cx      print*,'     xcm,ycm=',xcm,ycm
cx      print*,'         car="',car,'"'
cx      print*,'       ichar(car)=',ichar(car)
cx      print*,'       outfil=',ptout
cx      print*,'        icod=',icod
cx      if(lcod.gt.0)then
cx        print*,'         cod="',cod(1:lcod),'"'
cx      endif
cx      if(litm.ne.0)then
cx        print*,'         itm= "',itm(1:litm),'"'
cx      endif
cx      if(ltexte.gt.0)then
cx        print*,'       texte="',texte(1:ltexte),'"'
cx      endif
      xxcm=xcm    ! sauve les coordonnees du clique en % ecran
      yycm=ycm
      carhit=car
      if(rflx.eq.input)then ! inpad 
        token=input !input
        ltext=ltexte
        if(ltexte.gt.0)then                ! sauve le texte entre 
          text(1:ltext)=texte(1:ltexte)
          call instxt(outfil,text(1:ltext))   ! affiche le texte entre
          call afftxt(outfil)
        endif
        return
      endif

      goto(9998,9999,1,2,3,4,5,6,7,8,9
     +  ,10,11,12,13,14,15,16,17,18,19
     +  ,20,21,22,23,24,25,26,27,28,29
     + ),rflx+2
       print*,'REFLXG: NUMERO DE REFLEXE INCONNU:',rflx                 #FR
C      print*,'REFLXG: UNKNOWN REFLEX NUMBER:',rflx                     #GB
       call enddev(abs(devic))
       call dring
       call dring
       stop 'GRAVE ERREUR: REFLEXE INCONNU'                             #FR
C      stop 'ERROR: UNKNOWN REFLEX'                                     #GB

9998  continue   ! reflexe -1 : reflexe par defaut )
      if(car.eq.redraw )then
      elseif(car.eq.resize )then
      elseif(car.eq.pop)then
        token=touche_pop ! touche_pop
      elseif(car.eq.mark)then
        token=touche_mark ! touche_mark
      elseif(car.eq.shell)then
        token=touche_shell ! touche_shell
        call instxt(outfil,'SHELL: Montrer l''autre coin')              #FR
C       call instxt(outfil,'SHELL: Pick the other corner')              #GB
        call afftxt(outfil)
      elseif(car.eq.exit)then
        token=touche_exit ! touche_exit
      elseif(car.eq.move)then
        token=touche_move ! touche_move
        call instxt(outfil,'MOVE: Montrer la nouvelle position du coin')#FR
C       call instxt(outfil,'MOVE: Pick the new position of that corner')#GB
        call afftxt(outfil)
      elseif(car.eq.grow)then
        token=touche_grow ! touche_grow
        call instxt(outfil,'GROW: Montrer la nouvelle position du coin')#FR
C       call instxt(outfil,'GROW: Pick the new position of that corner')#GB
        call afftxt(outfil)
      elseif(.not.helpp(ptbut,car,token))then  ! cas du help 
cx        print*,'reflx -1  ltexte=',ltexte
c        if(outfil.gt.0)then   ! si terminal sans ecran on interprete
        if(car.ne.'''')then 
cx          print*,'on interprete'
          ptbut=itrprt(car,outfil,ptin,texte,ltexte,rflx,token)
cx          print*,' rflx=',rflx,' token=',token,' ptbut=',ptbut
cx          if(ltexte.gt.0)then
cx            print*,'       texte="',texte(1:ltexte),'"'
cx          endif
        endif
        ltext=ltexte
        if(ltexte.gt.0)then
          text(1:ltext)=texte(1:ltexte)
        endif
        if(rflx.gt.0)then
          goto 10000 ! re analyse du reflexe 
        endif
        if(token.le.0)then
          token=input !input
        endif
c        print*,'reflx -1 ptbut=',ptbut,' rflx=',rflx
c        if(outfil.eq.0)then
c          print*,'reflx -1 renvoie  ltexte=',ltexte
c          rflx=input
c          goto 10000 ! re analyse du reflexe 
c        endif
      endif
      return

9999  continue ! reflexe =0 :initialisation 
      return

1     continue  ! reflexe ecran 
c      print*,'reflxg ecran',xxcm,yycm
c      print*,'  fenetre=',(f(k,fmark),k=1,4)
      if(nbbout.eq.1)return        ! si une seule touche sur la souris 
cx      if(ichar(car).eq.tbout(1))then  ! GROW SUR BOUTON 1 DE LA SOURIS
cx        call instxt(outfil,
cx     +  'GROW: Montrez la nouvelle position de ce coin')
cx        call afftxt(outfil)
cx        token=souris_1    ! souris_1 pour la grammaire 
cx      elseif(nbbout.ge.3.and.ichar(car).eq.tbout(3))then  !POP ET MARQUAGE SUR BOUTON 3 DE LA SOURIS 
cx        token=souris_3    ! souris_3 pour la grammaire 
cx      endif
      return                                                      

2     continue ! reflexe des boutons gestion ecran
      if(token.eq.bouton_pop)then !pop
        call instxt(outfil,'POP: Montrer la fenetre')                   #FR
C       call instxt(outfil,'POP: Pick the window')                      #GB
      elseif(token.eq.bouton_mark)then !mark
        call instxt(outfil,'MARK: Montrer la fenetre')                  #FR
C       call instxt(outfil,'MARK: Pick the window')                     #GB
      elseif(token.eq.bouton_shell)then !shell
        call instxt(outfil,'SHELL: Montrer 2 positions')                #FR
C       call instxt(outfil,'SHELL: Pick two corner positions')          #GB
      elseif(token.eq.bouton_exit)then !exit
        call instxt(outfil,'EXIT: Montrer la fenetre')                  #FR
C       call instxt(outfil,'EXIT: Pick the window')                     #GB
      elseif(token.eq.bouton_move)then !move
        call instxt(outfil,
     +            'MOVE: Montrer le coin a bouger d''une fenetre')      #FR
C    +            'MOVE: Pick the window corner you want to move')      #GB
      elseif(token.eq.bouton_grow)then !grow
        call instxt(outfil,
     +            'GROW: Montrer le coin a modifier d''une fenetre')    #FR
C    +            'GROW: Pick the window corner you want to change')    #GB
      elseif(token.eq.zoom_plus)then !zoom +
        call instxt(outfil,
     +            'ZOOM+: Montrer 2 points dans la fenetre marquee')    #FR
C    +            'ZOOM+: Pick two points in the marked window')        #GB
      elseif(token.eq.zoom_moins)then !zoom -
        call instxt(outfil,
     +            'ZOOM-: Montrer 2 points dans la fenetre marquee')    #FR
C    +            'ZOOM-: Pick two points in the marked window')        #GB
      elseif(token.eq.exec)then !exec
        call instxt(outfil,'EXEC: Tapez votre commande.')               #FR
C       call instxt(outfil,'EXEC: Enter your command.')                 #GB
      elseif(token.eq.list_obj)then !lister objet
        call lister_obj(outfil)  ! liste des fichiers deja dans la fenetre      
        return
      endif
      call afftxt(outfil)
      return

3     continue ! reflexes de lecture
      pstktx=0   ! init pointeur pile des textes
      if(fmark.le.0.and.token.ne.outbd)then
        call instxt(outfil,
     +  'GESTION ECRAN: ATTENTION: pas de fenetre marquee')             #FR
C    +  'GESTION ECRAN: ATTENTION: no marked window')                   #GB
        call afftxt(outfil)
        call dring
      endif
      if(token.eq.det_obj)then    !detruire objet
        call lister_obj(ptoutbd)  ! liste des fichiers deja dans la fenetre      
        call instxt(outfil,
     +  'Cliquez dans la fenetre du haut le nom de l''objet a detruire')#FR
C    +  'Pick in the upper window the object name you want to delete')  #GB
      elseif(token.eq.msh3)then !lire objet
        call lister_obj(ptoutbd)  ! liste des fichiers deja dans la fenetre      
c        call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
c     +             ,onof,desbt,afic,rflxx)
        call instxt(outfil,
     +'Nom de l''objet de type "'//cod(1:lcod)//'" a lire et a ajouter')#FR
C    +'Name of the object of type "'//cod(1:lcod)//'" to read and add') #GB
        if(cod(1:lcod).eq.'msh2')then
          call instxt(outfil,'On lira: xxx.faces et xxx.points')        #FR
C         call instxt(outfil,'We shall read: xxx.faces et xxx.points')  #GB
        elseif(cod(1:lcod).eq.'msh3')then
          call instxt(outfil,'On lira: xxx.noboite et xxx.points')      #FR
          call instxt(outfil,'     Ou: xxx.noboite et xxx.mesh')        #FR
          call instxt(outfil,'Si on ne trouve pas:On lira: xxx.amdba3') #FR
C         call instxt(outfil,'We shall read: xxx.noboite & xxx.points') #GB
C         call instxt(outfil,'           Or: xxx.noboite & xxx.mesh')   #GB
C         call instxt(outfil,'If we do not find: We  read: xxx.amdba3') #GB
        elseif(cod(1:lcod).eq.'mesh')then
          call instxt(outfil,'On lira: xxx.mesh')                       #FR
C         call instxt(outfil,'We shall read: xxx.mesh')                 #GB
        elseif(cod(1:lcod).eq.'emc2')then
          call instxt(outfil,'On lira: xxx.am_fmt')                     #FR
          call instxt(outfil,'Si on ne trouve pas:On lira: xxx.amdba')  #FR
          call instxt(outfil,'Si on ne trouve pas:On lira: xxx.am')     #FR
          call instxt(outfil,'Si on ne trouve pas:On lira: xxx.fmt')    #FR
          call instxt(outfil,'Si on ne trouve pas:On lira: xxx.ftq')    #FR
C         call instxt(outfil,'We shall read: xxx.am_fmt')               #GB
C         call instxt(outfil,'If we do not find: We  read: xxx.amdba')  #GB
C         call instxt(outfil,'If we do not find: We  read: xxx.am')     #GB
C         call instxt(outfil,'If we do not find: We  read: xxx.fmt')    #GB
C         call instxt(outfil,'If we do not find: We  read: xxx.ftq')    #GB
        elseif(cod(1:lcod).eq.'sd_b')then
          call instxt(outfil,'Lecture des solutions:On lira: xxx.bb')   #FR
C         call instxt(outfil,'Read solutions:We shall read: xxx.bb')    #GB
        elseif(cod(1:lcod).eq.'blec')then
          call instxt(outfil,'Generalisation lecture des solutions')    #FR
          call instxt(outfil,'    On lira: xxx.BB')                     #FR
C         call instxt(outfil,'Generalisated solutions read')            #GB
C         call instxt(outfil,'    We shall: xxx.BB')                    #GB
        elseif(cod(1:lcod).eq.'nopo')then
          call instxt(outfil,'On lira: xxx.nopo')                       #FR
C         call instxt(outfil,'We shall read: xxx.nopo')                 #GB
        elseif(cod(1:lcod).eq.'fonc')then
          call instxt(outfil,'On lira la courbe | surface: xxx.fonc')   #FR
C         call instxt(outfil,'We shall read curve | surface: xxx.fonc') #GB
        else
          call instxt(outfil,'LECTURE NON ENCORE IMPLEMENTEE."'         #FR
C         call instxt(outfil,'NOT YET IMPLEMENTED READ."'               #GB
     +       //cod(1:lcod)//'"')
          call dring
        endif
c        print*,'reflxg 3 incremente pstktx',pstktx
        pstktx=mod(pstktx+1,mxsktx)       ! empile le texte clique ( le type)
        lstktx(pstktx)=lcod
        if(lcod.gt.0)then  ! le code du bouton est pris comme le type 
          stktxt(pstktx)(1:lcod)=cod(1:lcod)
        endif
      endif
      call afftxt(outfil)
      return

4     continue  ! clique des 2 ecrans de lecture 
c      if(token.eq.outbd.and.pstktx.ne.0)then
c        pstktx=0   ! init pointeur pile des textes
c        call instxt(outfil,'Cliquez dans l''autre ecran')
c        call instxt(outfil,
c     + ' sur la ligne apres laquelle vous voulez inserer')
c        call afftxt(outfil)
c      endif
cx      print*,'reflxg 4 incremente pstktx',pstktx,ltexte
      pstktx=mod(pstktx+1,mxsktx)       ! empile le texte clique 
      if(ltexte.gt.0) ltexte=longg(texte(1:ltexte))
      if(ltexte.gt.0)then
        stktxt(pstktx)=texte(1:ltexte)
        lstktx(pstktx)=ltexte
cx        print*,'texte="',texte(1:ltexte),'"'
cx        print*,'reflxg 4: empile "'
cx     +    ,stktxt(pstktx)(1:lstktx(pstktx)),'"  en:',pstktx
      endif
      return

5     continue ! reflexe numero particulier a voir
      call instxt(outfil,'Donnez le numero particulier a voir')         #FR
C     call instxt(outfil,'Enter a particular number to look at')        #GB
      call afftxt(outfil)
      call dring
      return

6     continue ! reflexe demande de coupe 3/2 points
      pskxyz=0   ! init pointeur pile des xyz 
      call bonoff(pticod(trois_points),.true.)
      call bonoff(pticod(trois_points_proche),.false.)
      call bonoff(pticod(equa_plan_coupe),.false.)
      call bonoff(pticod(trois_coor),.false.)
      if(dimfen(fmark).eq.3)then
        call instxt(outfil,'Montrez 3 points sur l''objet affiche')     #FR
C       call instxt(outfil,'Pick 3 points on the object ')              #GB
      elseif(dimfen(fmark).eq.3)then
        call instxt(outfil,'Montrez 2 points sur l''objet affiche')     #FR
C       call instxt(outfil,'Pick 2 points on the object ')              #GB
      endif
      call afftxt(outfil)
      call dring
      return

7     continue ! reflexe demande de coupe equation de plan
      pstktx=0   ! init pointeur pile des textes 
      call bonoff(pticod(trois_points),.false.)
      call bonoff(pticod(trois_points_proche),.false.)
      call bonoff(pticod(equa_plan_coupe),.true.)
      call bonoff(pticod(trois_coor),.false.)
      if(dimfen(fmark).eq.3)then
        call instxt(outfil,'Donnez les 4 coefs de'                      #FR
     +       //' l''equation du plan de coupe Ax+By+Cz+D=0')            #FR
C       call instxt(outfil,'Enter  4 coefficients of the'               #GB
C    +       //' cuting plan equation  Ax+By+Cz+D=0')                   #GB
      elseif(dimfen(fmark).eq.3)then
        call instxt(outfil,'Donnez les 3 coefs de'                      #FR
     +       //' l''equation de la droite de coupe Ax+By+D=0')          #FR
C       call instxt(outfil,'Enter  3 coefficients of the'               #GB
C    +       //' cuting line equation  Ax+By+D=0')                      #GB
      endif
      call afftxt(outfil)
      call dring
      return

8     continue  ! reflexe demande de coupe 3/2 points proche points maillage
      pskxyz=0   ! init pointeur pile des xyz 
      call bonoff(pticod(trois_points),.false.)
      call bonoff(pticod(trois_points_proche),.true.)
      call bonoff(pticod(equa_plan_coupe),.false.)
      call bonoff(pticod(trois_coor),.false.)
      if(dimfen(fmark).eq.3)then
        call instxt(outfil,
     +  'Montrez 3 points pres points du maillage sur l''objet affiche')#FR
C    +  'Pick 3 points near the mesh of the object')                    #GB
      elseif(dimfen(fmark).eq.3)then
        call instxt(outfil,
     +  'Montrez 2 points pres points du maillage sur l''objet affiche')#FR
C    +  'Pick 2 points near the mesh of the object')                    #GB
      endif
      call afftxt(outfil)
      call dring
      return

9     continue  !reflexe coupe 3/2 points donnes par leurs coordonnees 
      pstktx=0   ! init pointeur pile des textes 
      pskxyz=0   ! init pointeur pile des xyz 
      call bonoff(pticod(trois_points),.false.)
      call bonoff(pticod(trois_points_proche),.false.)
      call bonoff(pticod(equa_plan_coupe),.false.)
      call bonoff(pticod(trois_coor),.true.)
      if(dimfen(fmark).eq.3)then
        call instxt(outfil,'Donnez les 3 coordonnees des'               #FR
     +  //               ' 3 points definissant le plan de coupe')      #FR
        call instxt(outfil,'Donnez le x,y,z du 1er point')              #FR
C       call instxt(outfil,'Enter 3 coordinates of the'                 #GB
C    +  //               ' 3 points defining the cutting plan')         #GB
C       call instxt(outfil,'Enter x,y,z of the first point')            #GB
      elseif(dimfen(fmark).eq.3)then
        call instxt(outfil,'Donnez les 2 coordonnees des'               #FR
     +  //               ' 2 points definissant la droite de coupe')    #FR
        call instxt(outfil,'Donnez le x,y du 1er point')                #FR
C       call instxt(outfil,'Enter the 2 coordinates of the'             #GB
C    +  //               ' 2 points defining the cutting line')         #GB
C       call instxt(outfil,'Enter x,y of the first point')              #GB
      endif
      call afftxt(outfil)
      call dring
      return

10    continue ! reflexes des boutons d'edition des isovaleurs
        call bonoff(ptbiso,.false.)
c        call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
c     +             ,onof,desbt,afic,rflxx)
        ptbiso=ptbut
        call bonoff(ptbiso,.true.)
      return

11    continue ! relflexes pour les autres boutons des isovaleurs  
        call bonoff(ptbiso,.false.)
        ptbiso=0
        ptiso=0
      return

12    continue !reflexe ecran_iso 
      return
  
13    continue !reflexe decoration edition
      if(ptbcom.gt.0) call bonoff(ptbcom,.false.)
c      call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
c     +             ,onof,desbt,afic,rflxx)
      pstktx=0
      ptbcom=ptbut
      if(icod.eq.c_choix)then
        cpxy=0
        if(chxcom.eq.ctext)then
          chxcom=ctrait
        elseif(chxcom.eq.ctrait)then
          chxcom=ccad
        elseif(chxcom.eq.ccad)then
          chxcom=ciso
        elseif(chxcom.eq.ciso)then
          chxcom=caxe
        elseif(chxcom.eq.caxe)then
          chxcom=ctext
        endif
        call ini_decor1
      elseif(icod.eq.c_type)then
        if(typcom.eq.continue)then
          typcom=pointille
        elseif(typcom.eq.pointille)then
          typcom=tirete
        elseif(typcom.eq.tirete)then
          typcom=mixte
        elseif(typcom.eq.mixte)then
          typcom=transparent
        elseif(typcom.eq.transparent)then
          typcom=continue
        endif
        call ini_decor2
      elseif(icod.eq.c_couleur)then
        call couleur(coucom(1),coucom(2),coucom(3),outfil,'fmenus')
c        call instxt(outfil,'COULEUR DECORATION NON IMPLEMENTEE!!!!!!')
c        call afftxt(outfil)
      call dring
      elseif(icod.eq.c_thick)then
        thicom=valgr
      elseif(icod.eq.c_taille)then
        sizcom=valgr
      elseif(icod.eq.c_centrage_x)then
        ctxcom=valgr
      elseif(icod.eq.c_centrage_y)then
        ctycom=valgr
      elseif(icod.eq.c_angle)then
        angcom=valgr
      endif
      return

14    continue  !autres reflexe decoration 
      if(ptbcom.ne.ptbut)then
        if(ptbcom.gt.0) call bonoff(ptbcom,.false.)
        call bonoff(ptbut,.true.)
        ptbcom=ptbut
      endif
      return

15    continue     !reflexes des fonction 
c      call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
c     +             ,onof,desbt,afic,rflxx)
      if(icod.eq.equa1_fonc)then
        call instxt(outfil,'Edition de l''equation 1')                  #FR
C       call instxt(outfil,'Editing of the equation 1')                 #GB
      elseif(icod.eq.equa2_fonc)then
        call instxt(outfil,'Edition de l''equation 2')                  #FR
C       call instxt(outfil,'Editing of the equation 2')                 #GB
      elseif(icod.eq.equa3_fonc)then
        call instxt(outfil,'Edition de l''equation 3')                  #FR
C       call instxt(outfil,'Editing of the equation 3')                 #GB
      elseif(icod.eq.name_fonc)then
        call instxt(outfil,'Edition du nom de l''equation')             #FR
C       call instxt(outfil,'Editing of the name of the equation')       #GB
      endif
      if(ltexte.gt.0)call instxt(outfil,texte(1:ltexte))
      call afftxt(outfil)
c     initialiser inpad avec le texte
      if(ltexte.gt.0)call inintx(ptin,texte(1:ltexte))
      return

16    continue  !reflexe voirsousdoms 
      ltext=ltexte
      if(ltexte.gt.0)then
         text(1:ltext)=texte(1:ltexte)
c        initialiser inpad avec le texte
         call inintx(pticod(voirsousdoms),texte(1:ltexte))
      endif
      return

17    continue 
      call instxt(outfil,'QUID: Montrez un element sur l''objet'        #FR
     +           //' affiche')                                          #FR
C     call instxt(outfil,'QUID: Pick an element on the object'          #GB
C    +           //' in the window')                                    #GB
      call afftxt(outfil)
      call dring
      pskxyz=0   ! init pointeur pile des xyz 
      pstktx=0
      return

18    continue 
      return

19    continue 
      return

20    continue 
      return

21    continue 
      return

22    continue 
      return

23    continue
      return

24    continue
      return

25    continue 
      return

26    continue  
      return

27    continue 
      return

28    continue
      return

29    continue
      return

      end
