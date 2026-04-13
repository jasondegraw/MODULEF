      subroutine scnbut(token,ptbut,reflex,ptoutx)
      integer token
      integer ptbut,ptoutx
      external reflex
c     scanner des boutons
c     en in:
c       reflex = fonction de reflexe declenchee a chaque clique
c       ptoutx = pointeur sur un outxt ou 0 ( pour sortie des messages de SCNBUT)
c               SUBROUTINE REFLEX(reflx(ptbut),token,ptbut,xcm,ycm,x,y
c                                 ,car,texte,ltexte)
c               en in:
c                 reflx(ptbut) = numero de reflex du bouton clique
c                        token = icode du bouton clique
c                        ptbut = pointeur sur bouton clique
c                      xcm,ycm = coordonnees du clique en cm.
c                          x,y = coordonnees du clique en relatif / bouton clique
c                          car = caracter de validation du clique
c                        texte = texte eventuelement entre si on a clique un intxt
c                       ltexte = nombre de caracteres de texte
c              en out:
c                        token = token rendu (generalement icode(ptbut) )
c                        ptbut = pointeur sur bouton clique
c     en out:
c       token = code entier du bouton designe
c       ptbut = pointeur sur bouton
c      
c     si on a clique avec la souris:
c             =====================
c         si c'est dans un "curseur" alors
c                on met a jour le cadran et la valeur du curseur
c         sinon si c'est dans un "outxt" et si le clique est dans l'ascenceur alors
c                on met a jour l'ascenceur 
c                et on refait un scan
c         on fait le reflexe utilisateur
c     si on a fait une entree au clavier:
c             ==========================
c         si c'est dans "intxt" alors
c                on entre la suite des caracteres 
c                on fait le reflexe utilisateur
c         sinon si c'est dans un "curseur" alors
c                on met a jour le cadran et la valeur du curseur
c                on fait le reflexe utilisateur
c         sinon si c'est dans un "outxt" et si c'est une commande alors
c                on l'effectue
c                et on refait un scan
c         sinon ( on a tape n'importe ou)
c                on fait le reflexe utilisateur par defaut (-1)

      include 'boutons.ins'
      include 'key_board.ins'
      external longg,ptccod
      integer longg,ptccod
c ======================================================================
      integer lid,ltexte
      real xcm,ycm,x,y
      character*1 car
      character*255 id
      character*255 texte
      integer i
      logical souris,desig
      integer count
      save count,lid,id
      data count/0/
      
      if(count.eq.0)then  ! initialisation des reflexes 
        call reflex(0,0,0,0.,0.,0.,0.,' ',' ',1)
        texte=' '
        id=' '
        ltexte=1
        lid=1
        count=1
      endif
1     continue
      call masqui(ecran(1),ecran(2),ecran(3),ecran(4))
      call fentri(ecran(1),ecran(2),ecran(3),ecran(4))
2     continue
      souris=.false.
      if(existc)then  ! si une souris attachee au device 
        call getxyc(xcm,ycm,car)
        if(car.eq.redraw )then
          i=-1
          token=0
          call reflex(i,token,ptbut,xcm,ycm,x,y,car,id,lid)
          goto 1
        elseif(car.eq.resize )then
          goto 1
        endif
      else           ! si pas de souris attachee au device 
        ltexte=255
        texte=' '
        print*,'>>>'
        read(*,'(a)')texte
        ltexte=longg(texte)
        if(ltexte.le.0) goto 2
        ptbut=ptccod(texte(1:ltexte))
        car=texte(1:1)
        xcm=10.
        ycm=10.
        x=0.
        y=0.
        if(ptbut.gt.0)then  ! c'est un terminal
          token=icode(ptbut)
          if(reflx(ptbut).ne.0)then   ! reflexe utilisateur 
            call reflex(reflx(ptbut),token,ptbut,xcm,ycm,x,y
     +                            ,car,id,lid)
          endif
        else    ! c'est un identificateur
          call wchars(
     +      '"'//texte(1:ltexte)
     +      //'" n''est pas un terminal?')                              #FR
c    +      //'" is not a token?')                                      #GB
          lid=ltexte
          id(1:lid)=texte(1:ltexte)
c         on declenche le reflexe utilisateur par defaut (-1)
          i=-1
          token=0
          call reflex(i,token,ptbut,xcm,ycm,x,y,car,id,lid)
cc          goto 2
        endif
        return
      endif
      do i=1,nbmous
        if(car.eq.mouse(i))then
          souris=.true.
        endif
      enddo
      if ( souris ) then
c       entree a la souris
c       ==================
        do  ptbut = 1,nbbut
          if(affic(ptbut).and.desbut(ptbut))then  ! si bouton designable  et affichable
            if(xcm.ge.xycm(1,ptbut).and.xcm.le.xycm(2,ptbut).and.
     +         ycm.ge.xycm(3,ptbut).and.ycm.le.xycm(4,ptbut))then
              ltexte=0
c             renvoie les coordonnees relatives au bouton
              x=(xcm-xycm(1,ptbut))/(xycm(2,ptbut)-xycm(1,ptbut))
              y=(ycm-xycm(3,ptbut))/(xycm(4,ptbut)-xycm(3,ptbut))
              if( typbut(ptbut).eq.curs)then     ! reflexe systeme pour curseur
c               on fait la mise a jour du curseur d'apres la position du curseur
                call updcur(ptbut,xcm,ycm)
              elseif(typbut(ptbut).eq.outxt)then  ! reflexe systeme pour outxt 
c               analyse du clique de l'outxt ( ascenceur )
                call outxx(ptbut,xcm,ycm,x,y,car,souris,desig
     +                ,texte,ltexte)
                if(.not.desig)goto 2 ! on rescan car le clique de outxt n'etait pas une designation
              endif
              token=icode(ptbut)
              if(reflx(ptbut).ne.0)then   ! reflexe utilisateur 
                call reflex(reflx(ptbut),token,ptbut,xcm,ycm,x,y
     +                            ,car,texte,ltexte)
              endif
              return
            endif
          endif
        enddo
c       on clique n'importe ou
        call instxt(ptoutx,
     +         'DESIGNATION EN DEHORS DES BOUTONS!!!!!')                #FR
c    +         'PICKING OUTSIDE THE BUTONS!!!!!')                       #GB
        call afftxt(ptoutx)
        goto 1
      else
c       entree clavier
c       ==============
        do  ptbut = 1,nbbut
          if(affic(ptbut).and.desbut(ptbut))then  ! si bouton designable  et affichable
            if(xcm.ge.xycm(1,ptbut).and.xcm.le.xycm(2,ptbut).and.
     +         ycm.ge.xycm(3,ptbut).and.ycm.le.xycm(4,ptbut))then
              x=(xcm-xycm(1,ptbut))/(xycm(2,ptbut)-xycm(1,ptbut))
              y=(ycm-xycm(3,ptbut))/(xycm(4,ptbut)-xycm(3,ptbut))
              if(car.eq.help)then
                ltexte=0    ! pas de texte entre 
                token=icode(ptbut)
c               on declenche le reflexe utilisateur par defaut (-1)
                i=-1
                call reflex(i,token,ptbut,xcm,ycm,x,y,car,texte,ltexte)
                return
              elseif(typbut(ptbut).eq.intxt)then  ! c'est dans un "intext" 
c                c'est dans intxt: reflexe systeme
                texte(1:1)=car
                ltexte=1
                call rintxt(ptbut,texte,ltexte,ptoutx,xcm,ycm) ! on lit la suite des caracteres 
                token=icode(ptbut)
                if(reflx(ptbut).ne.0)then     ! reflexe utilisateur 
                  call  reflex(reflx(ptbut),token,ptbut,xcm,ycm
     +                           ,x,y,car,texte,ltexte) 
                endif
                return
              elseif(typbut(ptbut).eq.curs)then  ! c'est  dans un "curseur" 
c               c'est dans curseur: reflexe systeme pour curseur
                texte(1:1)=car
                ltexte=1
c               mise a jour de la valeur du curseur d'apres le texte entre 
c                on lit la suite des caracteres et on declanche la calculette
                call rcurs(ptbut,texte,ltexte,ptoutx,xcm,ycm)
                token=icode(ptbut)
                if(reflx(ptbut).ne.0)then     ! reflexe utilisateur 
                  call  reflex(reflx(ptbut),token,ptbut,xcm,ycm
     +                           ,x,y,car,texte,ltexte) 
                endif
                return
              elseif(typbut(ptbut).eq.outxt)then  ! c'est  dans un "outxt" 
c               analyse du clique de l'outxt (  copy,....)
                call outxx(ptbut,xcm,ycm,x,y,car,souris,desig
     +                 ,texte,ltexte)
                if(.not.desig)goto 2 ! on rescan car "car" etait un caractere de commande pout outxt
              else          ! dans un bouton quelconque 
                ltexte=0    ! pas de texte entre 
                token=icode(ptbut)
c               on declenche le reflexe utilisateur par defaut (-1)
                i=-1
                call reflex(i,token,ptbut,xcm,ycm,x,y,car,texte,ltexte)
                return
              endif
            endif
          endif
        enddo
c       on a tape n'importe ou c'est peut etre un debut d'entree de commande ?
        ptbut=0   ! hors de tout
cc        ltexte=0  ! pas de texte entre 
        token=0   ! on a pointe n'importe ou 
c       on declenche le reflexe utilisateur par defaut (-1)
        i=-1
        call reflex(i,token,ptbut,xcm,ycm,x,y,car,texte,ltexte)
        return
      endif
      end
