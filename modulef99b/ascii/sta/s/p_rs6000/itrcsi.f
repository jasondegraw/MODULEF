      SUBROUTINE ITRCSI ( INSTRU, T1, T2, T3, IT1, IT2, IT3, STRING)
      INTEGER INSTRU
      REAL T1(*),T2(*),T3(*)
      INTEGER IT1(*),IT2(*),IT3(*)
      CHARACTER*(*) STRING
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3GE+
C  BUT : DEFINIR LE PERIFERIQUE SILICON GRAPHICS ( IRIS ) EN ENTREE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      SAVE
C=======================================================================
c     defini pour un device particulier la valeur de certaines touches
c         c'est la valeur rendue par getxyc
       include 'key_board.ins'
c=======================================================================
      REAL POS0X(100),POS0Y(100)
      INTEGER IZERO(2),IUN(2)
      CHARACTER*1 CHAR
      CHARACTER*(*) STRNG4*4
      REAL V1(2),V2(2),ZERO(2),EPAIS(2)
      INTEGER*2 ICUR,I0,I1,IIX,IIY
      LOGICAL LPOINT
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      REAL PIXEL,FILUNI
      INTEGER*4 LEFTMOUSE,KEYBD,MOUSEX,MOUSEY,IDEV
      INTEGER*4 MIDDLEMOUSE, RIGHTMOUSE
      INTEGER*4 IBX,IBY,IX,IY
      INTEGER*2 IDATA
      INTEGER*4 QREAD, GETVAL
C
C      INTEGER LEFTMOUSE,IX,IY,GETVAL,IDEV,LECTEU,IMPRIM,MOUSEX,MOUSEY
      INTEGER LECTEU,IMPRIM
      INTEGER I,L
C      PARAMETER ( LEFTMOUSE = 103, KEYBD = 513 )
      PARAMETER ( LEFTMOUSE = 103, MIDDLEMOUSE = 102, RIGHTMOUSE=101 )
      PARAMETER ( KEYBD = 513 )
      PARAMETER ( MOUSEX = 266 )
      PARAMETER ( MOUSEY = 267 )
C     { DEFINI LES 3 CARACTERES RENDUS  PAR LES 3 BOUTONS DE LA SOURIS}
C
      CHARACTER*1 MOUSE(3)
      CHARACTER*1 CAR1
      EXTERNAL GETSILICON
      DATA COUNT /0/, ZERO /0.,0./, IZERO /0,0/, IUN /1,1/
      DATA I0/0/, I1/1/
      DATA PIXEL /0.02734/
C
C     TOUTES LES COORDONNES RENDUES PAR CETTE SUBROUTINE SONT
C     EN CENTIMETRES
C
      GOTO(1,2,3,4,5,6,7,8,9),INSTRU
C     {INTERROGATION DU DEVICE}
C
      IF(INSTRU.LT.0)THEN
C     { IMPRESSION DANS I1= NUMERO D'ORDRE}
C
        IF(    INSTRU.EQ.-1)THEN
          CALL WCHARI(I1,'GL IBM RS 6000         (ENTREES POSSIBLES)')
          RETURN
C     { DEFINITION DES PARAMETRE D'AP
C
        ELSEIF(INSTRU.EQ.-2.OR.INSTRU.EQ.-3)THEN
C!         PAR DEFAUT ON DIT QUE LES BOUTONS DE LA SOURIS RENVOIENT
C!         PAR EXEMPLE LES CODES 101 102 103
C!         MAIS IL VAUT MIEUX QUE LES CODES RENDUS PAR LES 3 BOUTONS DE
C!         SOURIS SOIENT DIFFERENTS DE CEUX RENDUS PAR LE CLAVIER
C!         DONC LE CHOIX (101 102 103 )=(E F G) NE SEMBLE PAS JUDICIEUX.
C!         CHEZ NOUS NOUS AVONS PRIS (251 252 253)
          MOUSE(1)=CHAR(251)
          MOUSE(2)=CHAR(252)
          MOUSE(3)=CHAR(253)
          IT2(1)=ICHAR(MOUSE(1))
          IT2(2)=ICHAR(MOUSE(2))
          IT2(3)=ICHAR(MOUSE(3))
C         DEFINITION DES PARAMETRE D'APPEL AVEC DIALOGUE
          IF(INSTRU.EQ.-2)THEN
            L=1
          CALL RCHARS('  CARACTERE RENDU PAR LE  BOUTONS 1 DE LA SOURIS'
     +           ,MOUSE(1),L)
            IT2(1)=ICHAR(MOUSE(1))
          CALL RCHARS('  CARACTERE RENDU PAR LE  BOUTONS 2 DE LA SOURIS'
     +           ,MOUSE(2),L)
            IT2(2)=ICHAR(MOUSE(2))
          CALL RCHARS('  CARACTERE RENDU PAR LE  BOUTONS 3 DE LA SOURIS'
     +           ,MOUSE(3),L)
            IT2(3)=ICHAR(MOUSE(3))
            RETURN
          ELSEIF(INSTRU.EQ.-3)THEN
C           INITIALISATION PAR DEFAUT
            RETURN
          ENDIF
        ENDIF
      ENDIF
        PRINT*,'ITRCSI: GL IBM RS6000: CODOP INCONNU',INSTRU
      RETURN
    1 CONTINUE
C        ------   INITIALISATION DU PERIFERIQUE D'ENTREE   ----------
C        IT1= NUMERO DU PERIPHERIQUE
      MOUSE(1)=CHAR(IT2(1))
      MOUSE(2)=CHAR(IT2(2))
      MOUSE(3)=CHAR(IT2(3))
      print*,'INITIALISATION DE ITRCTSI  GL: IBM RS6000 '
     +      ,'"',mouse(1),'" "',mouse(2),'" "',mouse(3),'"'
      CALL GETSIZ ( IX,IY)
      CALL GETORI ( IBX, IBY )
c     valeurs des touches pour    GL IBM RS6000
      bs=char(8)
      cr=char(13)
      lf=char(10)         ! ctrl j
      del=char(127)
      mark=char(179)      ! ins
      line_del=char(21)   ! ctrl u
      char_del=char(28)
      marg_left=char(1)
      cmd=char(3)
      marg_right=char(5)
      pad_left=char(12)    ! ctrl l
      curs_down=char(193)
      pad_right=char(18)   ! ctrl r
      curs_left=char(195)
      next_window=char(29)
      curs_right=char(180)
      pad_up=char(191)     ! PgUp
      curs_up=char(194)
      pad_down=char(217)   ! PgDown
      pop=char(218)        ! home
      again=char(9)
      exit=char(4)
      back_space=char(196)
      return=char(13)
      funct1=char(192)
      funct2=char(193)
      funct3=char(194)
      funct4=char(195)
      funct5=char(196)
      funct6=char(197)
      funct7=char(198)
      funct8=char(199)
      funct9=char(187)
      funct10=char(185)
      funct11=char(184)
      funct12=char(183)
      shell=char(24)
      copy=char(15)
      tpast=char(25)
      grow=char(7)
      hold=char(19)
      cut=char(23)
      undo=char(31)
      move=char(12)
      help=char(197)   ! touche 5 du clavier numerique??
c     en shift
      funct0=char(186)
      sfunct0=char(190)
      sfunct1=char(208)
      sfunct2=char(209)
      sfunct3=char(210)
      sfunct4=char(211)
      sfunct5=char(212)
      sfunct6=char(213)
      sfunct7=char(214)
      sfunct8=char(215)
      sfunct9=char(191)
      sfunct10=char(223)
      sfunct11=char(224)
      sfunct12=char(225)
      smarg_right=char(206)
      spad_left=char(207)
      scurs_down=char(216)
      spad_right=char(217)
      scurs_left=char(218)
      snext_window=char(219)
      scurs_right=char(220)
      spad_up=char(221)
      scurs_up=char(222)
      spad_down=char(219)
      sagain=char(181)
      sread=char(182)
      spop=char(200)
      bell=char(7)
      redraw=char(254)
      resize=char(255)
      RETURN
 
    2 CONTINUE
C        ------   GETXY   -------------------------------------------
C        RENVOIE  T1(1)=X,T2(1)=Y
       CALL GETSILICON(T1(1),T2(1),CAR1,MOUSE,3)
cxC --- INITIALISATION DE LA QUEUE D'ENTREE
cx      CALL QRESET
cxC --- MISE EN QUEUE DES  TOUCHE DE LA SOURIS
cx      CALL QDEVIC ( KEYBD )
cx      CALL QDEVIC ( LEFTMOUSE )
cx      CALL QDEVIC ( MIDDLEMOUSE )
cx      CALL QDEVIC ( RIGHTMOUSE )
cxC --- ATTENTE QUE LA TOUCHE LEFTMOUSE SOIT PRESSEE
cx   10 CONTINUE
cx      IDEV = QREAD(IDATA)
cx      IF ( IDEV.NE.LEFTMOUSE .AND. IDEV.NE.RIGHTMOUSE .AND.
cx     &        IDEV.NE.MIDDLEMOUSE )  GOTO 10
cxC .OR. IDATA.NE.I1--- ATTENTE QUE LA TOUCHE LEFTMOUSE SOIT RELACHEE
cx   20 CONTINUE
cx      IDEV = QREAD(IDATA)
cx      IF ( IDEV.NE.LEFTMOUSE .AND. IDEV.NE.RIGHTMOUSE .AND.
cx     &        IDEV.NE.MIDDLEMOUSE )  GOTO 20
cxC .OR. IDATA.NE.I0 --- SORTIE DE LA QUEUE DE LA TOUCHE LEFTMOUSE
cx      CALL UNQDEV ( KEYBD )
cx      CALL UNQDEV ( LEFTMOUSE )
cx      CALL UNQDEV ( MIDDLEMOUSE )
cx      CALL UNQDEV ( RIGHTMOUSE )
cxC --- COOORDONNEES
cx      IX = GETVAL(MOUSEX)
cx      IY = GETVAL(MOUSEY)
cx      IX = IX - IBX
cx      IY = IY - IBY
cx      T1(1) = IX*PIXEL
cx      T2(1) = IY*PIXEL
      RETURN
 
    3 CONTINUE
C        ------   GETXYC   ------------------------------------------
C        RENVOIE  T1(1)=X,T2(1)=Y,IT1(1)=IC
       CALL GETSILICON(T1(1),T2(1),STRING(1:1),MOUSE,3)
      RETURN
 
    4 CONTINUE
C     STROKE (EDITION D'UNE LIGNE BRISEE)
C     EN ENTREE
C        IT1(1)= NOMBRE MAXIMUM DE POINTS A RENTRER
C        IT1(2)= CONTRAINTE
C           IT1(2)=0  PAS DE CONTRAINTES
C           IT1(2)=1 DEUX POINTS SUCCESSIFS DE LA COURBE ENTREE SONT
C                    SEPARES AU MIN PAR T3(1) C.M. ET AU MAX PAR T3(2) C
C     EN SORTIE
C     IT2(1)= NOMBRE DE POINTS EFFECTIVEMENT RENTRES
C        T1 = TABLEAU DES X EN C.M.
C        T2 = TABLEAU DES Y EN C.M.
C
C
C       UTILISATION DE STROKE
C     POUR ENTRER UN POINT:TAPEZ  I
C     POUR ENTRER LE DERNIER POINT QUE VOUS DESIREZ ENTRER:TAPER F
C     POUR ANNULER TOUS LES POINTS ENTRES:TAPEZ R
C     POUR ANNULER LE DERNIER POINT ENTRE:TAPEZ A
C     POUR ENTRER UN POINT ET SAVOIR COMBIEN SONT ENTRE:TAPEZ T
C     POUR ENTRER UN POINT ET CHANGER LE TYPE DE LIGNES TRACES TAPEZ C
C     POUR CHANGER L'EPAISSEUR DES TRAITS TAPEZ  E
C     REMARQUE:AU FUR ET A MESURE QUE LES POINTS SONT ENTRES,ILS SONT JO
C
      CALL ZSTROK(T1,T2,T3,IT1,IT2,GETSILICON,MOUSE,3)
      RETURN
 
    5 CONTINUE
C      PRINT*,'ITRCSI:GETEXT'
C     EN ENTREE
C       T1(1)=X DE DEBUT DU TEXTE A IMPRIMER EN C.M.
C       T2(1)=Y DE DEBUT DU TEXTE A IMPRIMER EN C.M.
C       STRING(1:IT1(1)) = TEXTE NON EDITABLE A IMPRIMER
C       IT1(1)=NOMBRE DE CARACTERES DU TEXTE NON EDITABLE A IMPRIMER
C       IT2(1)=NOMBRE DE CARACTERES MAXI A ENTRER
C       IT3(1)=NOMBRE DE CARACTERES DU TEXTE EDITABLE INITIAL
C       STRING(IT1(1)+1:IT1(1)+IT3(1))=TEXTE EDITABLE INITIAL
C     EN SORTIE
C       T3(1),T3(2)=X,Y DE LA FIN DU TEXTE ENTRE
C       IT3(1)=NOMBRE DE CARACTERES ENTRES
C       STRING(IT1(1)+1:IT1(1)+IT3(1))=TEXTE ENTRE
       CALL ZGTEXT(T1,T2,T3,IT1,IT2,IT3,STRING,GETSILICON,MOUSE,3)
      RETURN
 
    6 CONTINUE
C      PRINT*,'ITRCSI:GETNUM'
C     EN ENTREE
C       T1(1)=X DE DEBUT DU TEXTE A IMPRIMER EN C.M.
C       T2(1)=Y DE DEBUT DU TEXTE A IMPRIMER EN C.M.
C       STRING(1:IT1(1)) = TEXTE A IMPRIMER
C       IT1(1)=NOMBRE DE CARACTERES DU TEXTE A IMPRIMER
C       IT2(1)=TYPE DU NOMBRE A ENTRER ( 0 ENTIER, 1 REEL, 2 BOOLEEN)
C       IT2(2)= CONTRAINTE
C                 0=PAS DE CONTRAINTE
C                 1 CONTRAINTES MIN ET MAX SUR LES NOMBRES
C                    LES CONTRAINTES SE TROUVENT DANS:
C                   IT3(1)=MIN, IT3(2)=MAX POUR ENTIERS
C                   T3(1) =MIN, T3(2) =MAX POUR LES REELS
C
C     EN SORTIE
C       SUIVANT LE TYPE:
C       IT3(3)= NOMBRE ENTIER OU BOOLEEN (0=TRUE, 1=FALSE)
C        T3(3)= NOMBRE REEL
C       SI L'UTILISATEUR TAPE (RC) ON NE MODIFIE PAS LES VARIABLES EN OU
       CALL ZGNUM(T1,T2,T3,IT1,IT2,IT3,STRING,GETSILICON,MOUSE,3)
      RETURN
 
    7 CONTINUE
C        ------   GETHIT  -------------------------------------------
C      OUT:
C         IT1(1)= NUMERO DU SEGMENT DESIGNE
C         IT1(2)= VALEUR ASSOCIEE AUX COMPOSANTES ELEMENTAIRES DESIGNES
C                     ( VALEUR DONNEE PAR DEBAS(*)  SINON -1 )
      RETURN
 
    8 CONTINUE
C     TAILLE DE LA TABLETTE EN C.M. DANS T1
      CALL GETSIZ(IX,IY)
      T1(1)=0.
      T1(2)=IX*PIXEL
      T1(3)=0.
      T1(4)=IY*PIXEL
      RETURN
 
9     CONTINUE
C     RENVOIE DANS IT1(1) LE NOMBRE TOUCHES DE LA SOURIS
C             DANS IT2(*) LES CODES ENTIERS DE CES TOUCHES OU 0 SI CODE
C     3 BOUTONS SUR LA SOURIS
      IT1(1)=3
      DO 87656 I=1,IT1(1)
        IT2(I)=ICHAR(MOUSE(I))
87656 CONTINUE
      RETURN
 
      END
 
 
