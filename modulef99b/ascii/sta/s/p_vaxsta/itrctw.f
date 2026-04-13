      SUBROUTINE ITRCTW(INSTRU,T1,T2,T3,IT1,IT2,IT3,STRING)
*---------------------------------------------------------------------
*     BUT: VAXStation (DIGITAL) sous UIS.
*---------------------------------------------------------------------
*     PROGRAMMEURS: R.BRIZZI IPN ORSAY  1989
*                   F.HECHT et E.SALTEL  INRIA 1990
*.....................................................................
      IMPLICIT INTEGER (A-Z)
      REAL     T1(*), T2(*), T3(*)
      INTEGER IT1(*),IT2(*),IT3(*)
      CHARACTER *(*) STRING
*
      CHARACTER *1 C,flag
      CHARACTER *255 BUF,SAVBUF
      REAL TAILLE,SAVE_REEL,RR,VV,BB,X,Y,REEL,POSX(255)
      REAL XOLD,YOLD,XNEW,YNEW,XW,YH,X1,Y1,EPAIS
      REAL ZERO(2)
      INTEGER TYPE(2),IZERO(2),IUN(2)
*
      INCLUDE 'sys$library:uisentry'
      INCLUDE 'sys$library:uisusrdef'
      INCLUDE 'key_board.ins'
*
      COMMON /VWS_ID/VD_ID,WD_ID,KB_ID
      COMMON /WWW/XOLD,YOLD,XNEW,YNEW,KTYPE,KEYBUF,XW,YH,TAILLE
*
      DATA ZERO/0.,0./ ,IZERO/0,0/ ,IUN/1,1/
*
      GOTO( 1,2,3,4,5,6,7,8,9 ),INSTRU
c      {interrogation du device}
      if(instru.lt.0)then
c       { impression dans i1= numero d'ordre}
        if(    instru.eq.-1)then
          call wchari(i1,'VAXStation  sous UIS   (entrees possibles)')
          return
c       { definition des parametre d'appel}
        elseif(instru.eq.-2.or.instru.eq.-3)then
          return
c        { parametres par defauts ( sans dialogue) }
        elseif(instru.eq.-3)then
          return
        endif
      endif
      PRINT*,'ERREUR ITRCTW VAXstation SOUS UIS: CODOP INCONNU',instru
      return
 
*.....................................................................
1     CONTINUE ! INITIALISATION DU TERMINAL
*.....................................................................
*
      FLAG = '1'
*     valeurs des touches
      bs   = char(8)
      cr   = char(13)
      del  = char(127)
      lf   = char(10)
*
      mark        = char(129)
      line_del    = char(130)
      char_del    = char(131)
      marg_left   = char(132)
      cmd         = char(133)
      marg_right  = char(134)
      pad_left    = char(135)
      curs_down   = char(136)
      pad_right   = char(137)
      curs_left   = char(138)
      next_window = char(139)
      curs_right  = char(140)
      pad_up      = char(141)
      curs_up     = char(142)
      pad_down    = char(143)
      pop         = char(144)
      again       = char(145)
      exit        = char(148)
      back_space  = char(149)
      return      = char(150)
      funct1      = char(192)
      funct2      = char(193)
      funct3      = char(194)
      funct4      = char(195)
      funct5      = char(196)
      funct6      = char(197)
      funct7      = char(198)
      funct8      = char(199)
      funct9      = char(200)
      shell       = char(205)
      copy        = char(232)
      tpast       = char(233)
      grow        = char(234)
      hold        = char(235)
      cut         = char(236)
      undo        = char(237)
      move        = char(238)
      help        = char(239)
      redraw      = char(254)
      resize      = char(255)
*
      CALL PERIFW(1,ZERO,ZERO,ZERO,IUN,IZERO,IZERO,IT2,' ')
      RETURN
*
*.....................................................................
2     CONTINUE ! ENTREE D'UNE POSITION
*.....................................................................
      FLAG = '2'
      CALL UIS_GETXYC(T1(1),T2(1),C,FLAG,1)
      RETURN
*
*.....................................................................
3     CONTINUE ! ENTREE D'UNE POSITION ET SAISIE D'UN CARACTERE
*.....................................................................
      FLAG = '3'
      CALL UIS_GETXYC(T1(1),T2(1),STRING(1:1),FLAG,1)
      RETURN
*
*.....................................................................
4     CONTINUE ! ENTREE D'UNE LIGNE BRISEE
*.....................................................................
*     STROKE (edition d'une ligne brisee)
*     en entree
*        it1(1)= nombre maximum de points a rentrer
*        it1(2)= contrainte
*           it1(2)=0  pas de contraintes
*           it1(2)=1 deux points successifs de la courbe entree sont
*                    separes au min par t3(1) c.m. et au max par t3(2)
*     c.m. en sortie
*     it2(1)= nombre de points effectivement rentres
*        t1 = tableau des x en c.m.
*        t2 = tableau des y en c.m.
*
*     utilisation de stroke
*     pour FINIR:taper f
*     pour ANNULER TOUS les points entres:tapez r
*     pour ANNULER LE DERNIER point entre:tapez a
*     pour SAVOIR combien de points sont entres:tapez t
*     pour CHANGER LE TYPE DES LIGNES tracees tapez c
*     pour CHANGER L'EPAISSEUR des traits tapez  e
*     remarque:au fur et a mesure que les points sont entres,ils sont
*     joints
      FLAG = '4'
      call zstrok(t1,t2,t3,it1,it2,uis_getxyc,flag,1)
      RETURN
*
*.....................................................................
5     CONTINUE ! ENTREE D'UN TEXTE (APPEL DE GETEXT)
*.....................................................................
*     en entree
*       t1(1)=x de debut du texte a imprimer en c.m.
*       t2(1)=y de debut du texte a imprimer en c.m.
*       string(1:it1(1)) = texte non editable a imprimer
*       it1(1)=nombre de caracteres du texte non editable a imprimer
*       it2(1)=nombre de caracteres maxi a entrer
*       it3(1)=nombre de caracteres du texte editable initial
*       string(it1(1)+1:it1(1)+it3(1))=texte editable initial
*     en sortie
*       t3(1),t3(2)=x,y de la fin du texte entre
*       it3(1)=nombre de caracteres entres
*       string(it1(1)+1:it1(1)+it3(1))=texte entre
*
      FLAG = '5'
       call zgtext(t1,t2,t3,it1,it2,it3,string,uis_getxyc,flag,1)
      RETURN
*
*......................................................................
6     CONTINUE ! ENTREE D'UN NOMBRE (APPEL DE GETNUM)
*......................................................................
*       t1(1)=x de debut du texte a imprimer en c.m.
*       t2(1)=y de debut du texte a imprimer en c.m.
*       string(1:it1(1)) = texte a imprimer
*       it1(1)=nombre de caracteres du texte a imprimer
*       it2(1)=type du nombre a entrer ( 0 entier, 1 reel, 2 booleen)
*       it2(2)= contrainte
*                 0=pas de contrainte
*                 1 contraintes min et max sur les nombres
*                    les contraintes se trouvent dans:
*                   it3(1)=min, it3(2)=max pour entiers
*                   t3(1) =min, t3(2) =max pour les reels
*
*     en sortie
*       suivant le type:
*       it3(3)= nombre entier ou booleen (0=true, 1=false)
*        t3(3)= nombre reel
*       si l'utilisateur tape (rc) on ne modifie pas les variables en
*       out
      FLAG = '6'
       call zgnum(t1,t2,t3,it1,it2,it3,string,uis_getxyc,flag,1)
      RETURN
*
*.....................................................................
7     CONTINUE !  ENTREE D'UNE IDENTIFICATION (GETHIT)
*.....................................................................
*      out:
*         it1(1)= numero du segment designe
*         it1(2)= valeur associee aux composantes elementaires designes
*                     ( valeur donnee par debas(*)  sinon -1 )
      IT1(1)=-1
      IT1(2)=-1
      RETURN
*
*.....................................................................
8     CONTINUE ! DIMENSION DE LA SURFACE D'ENTREE
*.....................................................................
      T1(1) = 0.
      T1(2) = XW
      T1(3) = 0.
      T1(4) = YH
      RETURN
*
*.....................................................................
9     CONTINUE ! NOMBRE DE BOUTONS DE LA SOURIS
*.....................................................................
c     renvoie dans it1(1) le nombre touches de la souris
c             dans it2(*) les codes entiers de ces touches
*                         ou 0 si ce code est indefini
      IT1(1) = 3
      DO I=1,IT1(1)
        IT2(I)= 249+I
      ENDDO
      RETURN
      END
