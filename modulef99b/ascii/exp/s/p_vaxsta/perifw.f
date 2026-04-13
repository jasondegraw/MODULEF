      SUBROUTINE PERIFW (ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
*---------------------------------------------------------------------*
*     BUT: VAXStation (DIGITAL) sous UIS.                             *
*---------------------------------------------------------------------*
*     PROGRAMMEURS: R.BRIZZI IPN ORSAY  1989                          *
*                   F.HECHT et E.SALTEL  INRIA 1990                   *
*.....................................................................*
      IMPLICIT INTEGER (A-Z)
      SAVE
*
      INTEGER ICH(*)
      REAL V1(*),V2(*),V3(*)
      CHARACTER *(*) STRING
*
      REAL WIDTH,HEIGHT,XVD1,YVD1,XVD2,YVD2
      REAL EPAIS,PI,ANGLE,DELTAX,DELTAY,DX,DY,HX,HY,DD,HH,DIST,DDX,DDY
      REAL XOLD,YOLD,XNEW,YNEW,XW,YH,TAILLE,X_TEXT,Y_TEXT
      REAL PX(100),PY(100),R(0:255),G(0:255),B(0:255)
      DIMENSION STYLE(0:3)
      CHARACTER *31 FONT(0:23)
*
      INCLUDE 'sys$library:uisentry'
      INCLUDE 'sys$library:uisusrdef'
      COMMON /VWS_ID/VD_ID,WD_ID,KB_ID
      COMMON /WWW/XOLD,YOLD,XNEW,YNEW,KTYPE,KEYBUF,XW,YH,TAILLE
*...................................................................*
      DATA PI/3.1415926/
*     styles des lignes
      DATA STYLE/'FFFFFFFF'X,'F0F0F0F0'X,'88888888'X,'FF0F0FF0'X/
*     Polices de caracteres
      DATA FONT / 'DTERMING03CK00PG0001UZZZZ02A000'
     &          , 'DTABER0I03WK00GG0001UZZZZ02A000'
     &          , 'DTABER0M03CK00GG0001UZZZZ02A000'
     &          , 'DTABER0R03WK00GG0001UZZZZ02A000'
     &          , 'DTABER0R07SK00GG0001UZZZZ02A000'
     &          , 'DTERMING03CK00PG0001UZZZZ02A000'
     &          , 'DTERMINM06OK00PG0001UZZZZ02A000'
     &          , 'DTABER0G03CK00GG0001UZZZZ02A000'
     &          , 'DTABER0I03WK00PG0001UZZZZ02A000'
     &          , 'DTABER0M06OK00GG0001UZZZZ02A000'
     &          , 'DTABER0R03WK00PG0001UZZZZ02A000'
     &          , 'DTABER0R07SK00PG0001UZZZZ02A000'
     &          , 'DVWSVT0G03CK00GG0001QZZZZ02A000'
     &          , 'DVWSVT0G03CK00PG0001QZZZZ02A000'
     &          , 'DVWSVT0I03WK00GG0001QZZZZ02A000'
     &          , 'DVWSVT0I03WK00PG0001QZZZZ02A000'
     &          , 'DVWSVT0N03CK00GG0001QZZZZ02A000'
     &          , 'DVWSVT0N03CK00PG0001QZZZZ02A000'
     &          , 'DVWSVT0N06OK00GG0001QZZZZ02A000'
     &          , 'DVWSVT0N06OK00PG0001QZZZZ02A000'
     &          , 'DVWSVT0R03WK00GG0001QZZZZ02A000'
     &          , 'DVWSVT0R03WK00PG0001QZZZZ02A000'
     &          , 'DVWSVT0R07SK00GG0001QZZZZ02A000'
     &          , 'DVWSVT0R07SK00GG0001QZZZZ02A000' /
      DATA COUNT / 1/
      DATA IS    /-1/
*
      GOTO( 1, 2, 3, 4, 5, 6, 7, 8, 9,10,
     &     11,12,13,14,15,16,17,18,19,20,
     &     21,22,23,24,25,26,27,28,29,30,
     &     31,32,33,34,35,36           ),ABS(ICODOP)
c      {interrogation du device}
      if(icodop.lt.0)then
c         { impression dans i1= numero d'ordre}
        if(    icodop.eq.-1)then
          call wchari(i1,'VAXStation  sous UIS   (entrees possibles)')
          return
c        { definition des parametre d'appel avec dialogue}
        elseif(icodop.eq.-2)then
          return
c        { parametres par defauts ( sans dialogue) }
        elseif(icodop.eq.-3)then
          return
        endif
      endif
      PRINT*,'ERREUR PERIFW VAXstation SOUS UIS: CODOP INCONNU',icodop
      RETURN
*
*.....................................................................*
1     CONTINUE !  INITIALISATION DU TERMINAL
*.....................................................................*
*
      IF ( COUNT.GT.1 ) THEN
*        Creation du Display Window et du Display Viewport
         WD_ID = UIS$CREATE_WINDOW(VD_ID,'SYS$WORKSTATION','MODULEF')
         CALL UIS$PUSH_VIEWPORT(WD_ID)
*        Default writing mode is overlay
         MODE = UIS$GET_WRITING_MODE(VD_ID,OATB)
         IF ( MODE.NE.UIS$C_MODE_OVER ) THEN
            CALL UIS$SET_WRITING_MODE(VD_ID,OATB,OATB,UIS$C_MODE_OVER)
            MODE = UIS$C_MODE_OVER
         ENDIF
         COUNT = 1
         RETURN
      ENDIF
*
      COUNT = COUNT + 1
*
*     Renseignements Hardware sur la station de travail
      CALL UIS$GET_HW_COLOR_INFO
     1('SYS$WORKSTATION',,INDICES,,MAPS,,,,,RES_INDICES,REGEN)
      IF ( MAPS.EQ.0 .OR. REGEN.NE.UIS$C_DEV_RETRO ) STOP
      MAP_SIZE = INDICES-RES_INDICES
*
*     Nombre de couleurs
      NBCOLO = MAP_SIZE
*
*     Creation de la Virtual Color Map
      VCM_ID = UIS$CREATE_COLOR_MAP(MAP_SIZE)
*
*     Dimensions de l'ecran
      CALL UIS$GET_DISPLAY_SIZE('SYS$WORKSTATION',XW,YH,,,,)
*
*     Creation du Virtual Display:
*
*     World coordinates of the virtual display space
      XVD1   = 0.
      YVD1   = 0.
      XVD2   = XW
      YVD2   = YH
*     Width and Height of the display viewport
      WIDTH  = XW
      HEIGHT = YH
*
      VD_ID=UIS$CREATE_DISPLAY(XVD1,YVD1,XVD2,YVD2,WIDTH,HEIGHT,VCM_ID)
*
*     Creation d'un Virtual KeyBord
      KB_ID = UIS$CREATE_KB('SYS$WORKSTATION')
      CALL UIS$DISABLE_DISPLAY_LIST(VD_ID)
*
*     Chargement de la carte de couleurs
      INDEX = -1
      DO IR = 0,5
      DO IG = 0,5
      DO IB = 0,5
      INDEX = INDEX + 1
      R(INDEX) = FLOAT(IR)/5.
      G(INDEX) = FLOAT(IG)/5.
      B(INDEX) = FLOAT(IB)/5.
      ENDDO
      ENDDO
      ENDDO
*
      DO IC = INDEX+1,NBCOLO-1
      K = IC-1-INDEX
      R(IC) = FLOAT(K)/(NBCOLO-INDEX-2)
      G(IC) = FLOAT(K)/(NBCOLO-INDEX-2)
      B(IC) = FLOAT(K)/(NBCOLO-INDEX-2)
      ENDDO
*
      CALL UIS$SET_COLORS(VD_ID,0,NBCOLO,R,G,B)
*
*     Attribute Block Number
      IATB  = 0
      OATB  = 1
*     Choix de la couleur initiale
      COLOR = NBCOLO-1
      CALL UIS$SET_WRITING_INDEX(VD_ID,IATB,OATB,COLOR)
*     Choix initial du style de ligne
      TYPE  = 0
      CALL UIS$SET_LINE_STYLE(VD_ID,OATB,OATB,STYLE(TYPE))
*     Epaisseur initiale des traits
      EPAIS = 0.01
      CALL UIS$SET_LINE_WIDTH(VD_ID,OATB,OATB,EPAIS,UIS$C_WIDTH_WORLD)
*     Police de caracteres
      JEUX = 0
      CALL UIS$SET_FONT(VD_ID,OATB,OATB,FONT(JEUX))
*     Taille initiale des caracteres
      TAILLE = 0.6
      CALL UIS$SET_CHAR_SIZE(VD_ID,OATB,OATB,,,TAILLE)
*     Angle initial d'un texte
      ANGLE = 0.
      CALL UIS$SET_TEXT_SLOPE(VD_ID,OATB,OATB,ANGLE)
*     Centrage initial
      DELTAX = 0.
      DELTAY = 0.
*     Position initiale de la croix
      XOLD = XW/10.
      YOLD = YH/10.
      RETURN
*.....................................................................*
2     CONTINUE ! DEFINITION DES CARACTERISTIQUES GRAPHIQUES
*.....................................................................*
*     I1 = Intensite
*     I2 = Clignotement
*     I3 = Couleur
*
      IF ( I3.EQ.COLOR .OR. I3.LT.0 )  RETURN
      IF ( I3.GE.NBCOLO ) THEN
         COLOR = NBCOLO - 1
      ELSE
         COLOR = I3
      ENDIF
      CALL UIS$SET_WRITING_INDEX(VD_ID,OATB,OATB,COLOR)
      IF ( MODE.NE.UIS$C_MODE_OVER ) THEN
         CALL UIS$SET_WRITING_MODE(VD_ID,OATB,OATB,UIS$C_MODE_OVER)
         MODE = UIS$C_MODE_OVER
      ENDIF
      RETURN
*
*.....................................................................*
3     CONTINUE ! DEFINITION DES TRAITS
*.....................................................................*
*     I1    = Type de ligne
*     V1(1) = Epaisseur du trait en millimetres
*
      IF ( I1.NE.TYPE)THEN
         TYPE = MIN(I1,3)
         IF(TYPE.GE.0)THEN
           CALL UIS$SET_LINE_STYLE(VD_ID,OATB,OATB,STYLE(TYPE))
         ENDIF
      ENDIF
      IF ( V1(1).LT.0.0 .OR. 0.1*V1(1).EQ.EPAIS ) RETURN
      EPAIS = 0.1*V1(1)
      IF ( MODE.NE.UIS$C_MODE_OVER ) THEN
         CALL UIS$SET_WRITING_MODE(VD_ID,OATB,OATB,UIS$C_MODE_OVER)
         MODE = UIS$C_MODE_OVER
      ENDIF
      CALL UIS$SET_LINE_WIDTH(VD_ID,OATB,OATB,EPAIS,UIS$C_WIDTH_WORLD)
      RETURN
*
*.....................................................................*
4     CONTINUE ! TRACE D'UN SEGMENT DE DROITE
*.....................................................................*
*     V1,V2  extremites du segment
*
      IF (IS .GE. 0) THEN
*        sommets de la facette
         IS = IS + 1
         PX(IS) = V1(1)
         PY(IS) = V1(2)
         IS = IS + 1
         PX(IS) = V1(1)
         PY(IS) = V1(2)
         RETURN
      ENDIF
      IF ( TYPE.LT.0 ) RETURN
      CALL UIS$LINE(VD_ID,OATB,V1(1),V1(2),V2(1),V2(2))
      RETURN
*
*.....................................................................
5     CONTINUE ! TRACE D'UN TEXTE
*.....................................................................
*     I1 = Nombre de caracteres
*     V1 = Position du texte
*     STRING = texte
*
      IF ( TYPE.LT.0 ) RETURN
      IF ( I1  .LE.0 ) RETURN
*
      DDX = DELTAX
      DDY = DELTAY
*
      IF ( I1.EQ.1 .AND. (STRING(1:1) .EQ. '.' .OR.
     1                    STRING(1:1) .EQ. '+' .OR.
     1                    STRING(1:1) .EQ. '*' .OR.
     1                    STRING(1:1) .EQ. '0' .OR.
     1                    STRING(1:1) .EQ. 'x' .OR.
     1                    STRING(1:1) .EQ. 'X' .OR.
     1                    STRING(1:1) .EQ. 'o' .OR.
     1                    STRING(1:1) .EQ. 'O'     ) ) THEN
 
         DDX = 0.5
         DDY = 0.5
      END IF
*
      X_TEXT = V1(1)
      Y_TEXT = V1(2)
*
      ANGLE = UIS$GET_TEXT_SLOPE(VD_ID,OATB)
      IF ( ANGLE.EQ.0. ) THEN
*        Dimensions du texte dans la font courante
         CALL UIS$MEASURE_TEXT(VD_ID,OATB,STRING(1:I1),DD,HH)
*        Centrage du texte
         X_TEXT = V1(1)-DDX*DD
         Y_TEXT = V1(2)+(1.-DDY)*HH
      ENDIF
*
      CALL UIS$SET_ALIGNED_POSITION(VD_ID,OATB,X_TEXT,Y_TEXT)
      CALL UIS$TEXT(VD_ID,OATB,STRING(1:I1),X_TEXT,Y_TEXT)
      RETURN
*
*....................................................................
6     CONTINUE ! DEBUT D'UNE ZONE DESSINABLE
*....................................................................
*     I1=nom
      RETURN
*
*....................................................................
7     CONTINUE ! FIN   D'UNE ZONE DESSINABLE
*....................................................................
      RETURN
*
*....................................................................
8     CONTINUE ! CARACTERISTIQUES DU TRACE DES TEXTES
*....................................................................
*     V1(1) = Taille des caracteres en centimetres.
*     V2(1) = Sens trace du texte en fraction de PI/2.
*     I1    = Jeux.
*     On cherche la police qui a la taille la plus proche de celle
*     demandee.
      JEUX = MIN(MAX(I1,0),23)
      CALL UIS$SET_FONT(VD_ID,OATB,OATB,FONT(JEUX))
      IF ( V1(1).GT.0. ) THEN
         TAILLE = V1(1)*1.25
         CALL UIS$SET_CHAR_SIZE(VD_ID,OATB,OATB,,,TAILLE)
      ENDIF
      IF ( 90.*V2(1).NE.ANGLE ) THEN
         ANGLE  = 90.*V2(1)
         CALL UIS$SET_TEXT_SLOPE(VD_ID,OATB,OATB,ANGLE)
      ENDIF
      IF ( MODE.NE.UIS$C_MODE_OVER ) THEN
         CALL UIS$SET_WRITING_MODE(VD_ID,OATB,OATB,UIS$C_MODE_OVER)
         MODE = UIS$C_MODE_OVER
      ENDIF
      RETURN
*
*...................................................................
9     CONTINUE ! DEBUT D'UNE FACETTE
*...................................................................
      IS = 0
      CALL UIS$SET_FONT(VD_ID,OATB,OATB,'UIS$FILL_PATTERNS')
      CALL UIS$SET_FILL_PATTERN(VD_ID,OATB,OATB,PATT$C_FOREGROUND)
      RETURN
*
*...................................................................
10    CONTINUE ! FIN D'UNE FACETTE
*...................................................................
      CALL UIS$PLOT_ARRAY(VD_ID,OATB,IS,PX,PY)
      CALL UIS$SET_FILL_PATTERN(VD_ID,OATB,OATB,)
      IS = -1
      RETURN
*
*...................................................................
11    CONTINUE ! EFFACEMENT DE L'ECRAN
*...................................................................
      CALL UIS$ERASE (VD_ID)
      RETURN
*
*...................................................................
12    CONTINUE ! AFFICHAGE D'UN SEGMENT: MISE EN EVIDENCE.
*...................................................................
*     ICH = nom du segment: ICH(1),ICH(2),ICH(3)
      RETURN
*
*...................................................................
13    CONTINUE ! OUVERTURE D'UN SEGMENT
*...................................................................
*     ICH(1) = nom du segment
      RETURN
*
*...................................................................
14    CONTINUE ! FERMETURE D'UN SEGMENT
*...................................................................
*     ICH(1) = nom du segment
      RETURN
*
*...................................................................
15    CONTINUE ! DESTRUCTION D'UN SEGMENT
*...................................................................
*     ICH = nom du segment: ICH(1),ICH(2),ICH(3)
      RETURN
*...................................................................
16    CONTINUE ! EFFACEMENT D'UN SEGMENT
*...................................................................
*     ICH(1) nom du segment
      RETURN
*...................................................................
17    CONTINUE ! TAILLE DE L'ECRAN EN CENTIMETRES (XMIN,XMAX,YMIN,YMAX)
*...................................................................
      V1(1) = 0.
      V1(2) = WIDTH
      V1(3) = 0.
      V1(4) = HEIGHT
      RETURN
*
*...................................................................
18    CONTINUE ! TEST D'EXISTENCE D'UN SEGMENT
*...................................................................
*     ICH(1) Nom du segment
*     Renvoie dans I2 :  0 s'il existe
*                        1 s'il n'existe pas
      RETURN
*
*...................................................................
19    CONTINUE ! Liste des segments existants
*...................................................................
*     Renvoie le nom du segment suivant;
*     En entree:
*     I1 = 1 : Initialisation de la recherche des noms
*     I1 = 0 : Nom suivant
*     En sortie:
*     I2 = 0 Si la cle suivante existe
*     I2 = 1 S'il n'y a plus de cle
*     ICH(1)..(3) = Nom de la cle
*
      RETURN
*
*...................................................................
20    CONTINUE ! MISE A JOUR DE L'ECRAN
*...................................................................
      RETURN
*...................................................................
21    CONTINUE ! FIN, FERMETURE DU PERIPHERIQUE
*...................................................................
      CALL UIS$DELETE_KB (KB_ID)
      CALL UIS$DELETE_DISPLAY (VD_ID)
      RETURN
*
*...................................................................
22    CONTINUE ! PASSAGE EN MODE STEREO
*...................................................................
*     Stereo  I1=1 (oui) I1=0 (Non)
      I1=0
      RETURN
*
*...................................................................
23    CONTINUE ! COULEUR COURANTE
*...................................................................
*     INQCOL: Renvoie dans V1(1),V2(1),V3(1) le R,V,B courant
      V1(1) = R(COLOR)
      V2(1) = G(COLOR)
      V3(1) = B(COLOR)
      RETURN
*
*...................................................................
24    CONTINUE ! METTRE LA COULEUR COURANTE
*...................................................................
*     Force V1(1),V2(1),V3(1) comme couleur courante
      DIST = 1.E+30
      DO II = 0,NBCOLO-1
      DD = (V1(1)-R(II))**2+(V2(1)-G(II))**2+(V3(1)-B(II))**2
      IF ( DD.LT.DIST )THEN
         I=II
         DIST = DD
      ENDIF
      ENDDO
      COLOR = I
      CALL UIS$SET_WRITING_INDEX(VD_ID,OATB,OATB,COLOR)
      RETURN
*
*...................................................................
25    CONTINUE ! NOMBRE DE COULEURS
*...................................................................
      I1 = NBCOLO
      RETURN
*
*...................................................................
26    CONTINUE ! DEFINIR UNE TABLE DE COULEURS
*...................................................................
      INDEX = 0
      DO I = I1,I2
         INDEX = INDEX + 1
         R(I) = V1(INDEX)
         G(I) = V2(INDEX)
         B(I) = V3(INDEX)
      ENDDO
      I3 = 0
      CALL UIS$SET_COLORS(VD_ID,I1,I2-I1+1,R(I1),G(I1),B(I1))
      RETURN
*
*...................................................................
27    CONTINUE ! LECTURE DE LA TABLE DE COULEUR ENTRE I1 ET I2
*...................................................................
      INDEX = 0
      DO I = I1,I2
         INDEX = INDEX +1
         V1(INDEX) = R(I)
         V2(INDEX) = G(I)
         V3(INDEX) = B(I)
      ENDDO
      RETURN
*
*...................................................................
28    CONTINUE ! CLIP HARD POUR LES TEXTES
*...................................................................
*     INPUT: V1(1) min en x de la zone (cm)
*            V1(2) max en x
*            V1(3) min en y
*            V1(4) max en y
*            I1 = 1 force le clip, 0 sinon
      IF ( I1.EQ.1 ) THEN
         CALL UIS$SET_CLIP(VD_ID,OATB,OATB,V1(1),V1(3),V1(2),V1(4))
      ELSE
         CALL UIS$SET_CLIP(VD_ID,OATB,OATB,,,,)
      ENDIF
      RETURN
*
*...................................................................
29    CONTINUE ! EFFACEMENT SELECTIF
*...................................................................
*     OUTPUT: I1=0 Si l'effacement selectif est possible, 1 sinon
      I1=0
      RETURN
*
*...................................................................
30    CONTINUE ! EXISTENCE D'ENTREES
*...................................................................
*     OUTPUT: I1=0 S'il existe des entrees au curseur (ou autre),
*     1 sinon.
*     Si des entrees existent on gardera le meme numero de terminal
*     (cf.ITRCTG)
      I1=0
      RETURN
*
*....................................................................
31    CONTINUE ! QUALITE MAXIMALE DES TEXTES
*...................................................................
*     OUTPUT: I1=0 si la qualite maximale des textes est hard_ware
*             I1=1 si la qualite maximale des textes est soft_ware
      I1=0
      RETURN
*
*...................................................................
32    CONTINUE ! CENTRAGE DU TEXTE
*.................................................................
*     CTRTXT centrage des TXTC: V1(1) => DELTAX,  V1(2) => DELTAY
      DELTAX = V1(1)
      DELTAY = V1(2)
      RETURN
*...................................................................
33    CONTINUE ! INQUIRE DU NOMBRE MAXIMUM DE SEGMENTS GERES
*...................................................................
      I1=0
      RETURN
*..................................................................
34    CONTINUE ! NUMERO DE LA COULEUR COURANTE
*..................................................................
      I1 = COLOR
      RETURN
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX  1 | 2 )
      PRINT*,'PAS DE HARD-COPY POUR PERIFW!'
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
