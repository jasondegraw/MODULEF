      SUBROUTINE PERIBM(INSTRU,V1,V2,V3,I1,I2,I3,ICH,STRING)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IBM-GDDM ENVIRONMENT
C  ---
C        Programmeur G.Seriani
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     NOMBRE DE COULEURS
      INTEGER NBCOLO,COLOR
      PARAMETER(NBCOLO=16, NTERM=3)
C
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(*),INSTRU,I1,I2,I3
      CHARACTER*(*) STRING ,COUT*1
      SAVE
C
C     TABLE DE COULEUR
C                   R     V      B    COLOR
C ----------------------------------------------------------------------
C     NOIR          0     0      0     0(8)         BLACK (background)
C     BLANC         1     1      1     1(7)         WHITE (antibackgr)
C     JAUNE         1     1      0     2(6)         YELLOW
C     ROUGE         1     0      0     3(2)         RED
C     VERT          0     1      0     4(4)         GREEN
C     BLEU          0     0      1     5(1)         BLUE
C     CYAN          0     1      1     6(5)         CYAN
C     MAGENTA       1     0      1     7(3)         MAGENTA
C     MARRON        .44   .1     0     8(16)        BROWN
C     MOUTARDE      .54   .7     0     9(14)        YELLOW-GREEN
C     ORANGE        1     .3     0    10(10)        ORANGE
C     VERT FONCE    0     .5     0    11(12)        DARK GREEN
C     BLEU FONCE    0     0      .5   12(9)         DARK BLUE
C     TOURQUOIS     0     .5     .7   13(13)        DARK TURQUOISE
C     POURPRE       1     0      .5   14(11)        PURPLE
C     GRIS          .5    .5     .5   15(15)        GRAY
C ----------------------------------------------------------------------
C
      INTEGER IBMCOL(0:NBCOLO-1)
      REAL R(0:NBCOLO-1),V(0:NBCOLO-1),B(0:NBCOLO-1)
      DATA R/0.,1.,1.,1.,0.,0.,0.,1.,.44,.54,1.,0.,0.,0.,1.,.5/
      DATA V/0.,1.,1.,0.,1.,0.,1.,0., .1, .7,.3,.5,0.,.5,0.,.5/
      DATA B/0.,1.,0.,0.,0.,1.,1.,1., 0., 0.,0.,0.,.5,.7,.5,.5/
      DATA IBMCOL/8, 7, 6, 2, 4, 1, 5, 3,16,14,10,12,9,13,11,15/
C     DATA IBMCOL/-1, 7, 6, 2, 4, 1, 5, 3,16,14,10,12,9,13,11,15/
C
      INTEGER IGSI(22)
      LOGICAL STEREO
      INTEGER*4 DEVOPT(6) /17,1,19,1,21,0/
      INTEGER*4 TYPE,FACETTE
      REAL RR,VV,DD,RRIC,VVIC,BBIC,DD1,DD2,DD3
      REAL DELTAX,DELTAY,DX,DY,TAILLE,EPAIS
      DATA TYPE/0/,FACETTE/0/
      DATA COUNT/0/
*
      ICON = IINFO('CONSOLE')
***** CALL DEBPER(3,INSTRU,V1,V2,V3,I1,I2,I3,ICH,STRING)
C     ----------------------------------------------------------------
C     ------------          AIGUILLAGE GENERAL            ------------
C     ----------------------------------------------------------------
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),INSTRU
 
C                            DEFINITION DES PARAMETRE D'APPEL AVEC
C                            DIALOGUE.
C
C                            INTERROGATION DU DEVICE.
C                            I1 = NUMERO D'ORDRE.
      IF(INSTRU.LT.0)THEN
        IF(    INSTRU.EQ.-1)THEN
          ICH(1)=I1
          CALL WCHARI(I1,'IBM - GDDM')
C         CALL FSINIT
C         CALL GSCLR
C         CALL FSQURY(0,1,18,IGSI)
C         CALL WCHARI(IGSI(1),' ... Device Family')
C         CALL WCHARI(IGSI(2),' ... I/O Capability')
C         CALL WCHARI(IGSI(3),' ... Rows')
C         CALL WCHARI(IGSI(4),' ... Columns')
C         CALL FSQURY(2,1,21,IGSI)
C         CALL WCHARI(IGSI(1),' ... Class')
C         CALL WCHARI(IGSI(2),' ... Interactive')
C         CALL WCHARI(IGSI(3),' ... X Pixel Size')
C         CALL WCHARI(IGSI(4),' ... Y Pixel Size')
C         CALL WCHARI(IGSI(5),' ... X Pixels x Meters')
C         CALL WCHARI(IGSI(6),' ... Y Pixels x Meters')
C         CALL WCHARI(IGSI(3)*1000/IGSI(5),' ... X Size (mm)')
C         CALL WCHARI(IGSI(4)*1000/IGSI(6),' ... Y Size (mm)')
C         CALL WCHARI(IGSI(7),' ... X Cell Pels')
C         CALL WCHARI(IGSI(8),' ... Y Cell Pels')
C         CALL WCHARI(IGSI(9),' ... Number of Colors')
C         CALL WCHARI(IGSI(11),' ... Avail. Choice')
C         CALL WCHARI(IGSI(12),' ... Avail. Locator')
C         CALL WCHARI(IGSI(13),' ... Avail. Pick')
C         CALL WCHARI(IGSI(13),' ... Avail. String')
C         CALL WCHARI(IGSI(13),' ... Avail. Stroke')
C         CALL WCHARS(' IBM 3090 ;  VM/CMS O.S.')
          RETURN
C                            CHOIX DE LA COULEUR DE FOND.
        ELSEIF(INSTRU.EQ.-2)THEN
          CALL WCHARS(' COULEUR DU FOND?')
          CALL WCHARS('    NOIR   .....  0')
          CALL WCHARS('    BLANC  .....  1')
          CALL WCHARS('    GRIS   .....  2')
          CALL WCHARS('    BLEU   .....  3')
          CALL WCHARS('    JAUNE  .....  4')
          CALL WCHARS('    ROSE   .....  5')
          CALL WCHARS('    BRUN   .....  6')
          ICH(1)=0
          CALL RINTG('DONNEZ LA COULEUR INITIALE DU FOND',ICH(1),0,6)
          RETURN
C                            FOND NOIR.
        ELSEIF(INSTRU.EQ.-3)THEN
          ICH(1)=0
          RETURN
        ENDIF
      ENDIF
      PRINT*,' %% ERREUR PERIBM : IBM-GDDM OPERATION : ',INSTRU,
     +       ' INCONNUE '
      RETURN
 
 
    1 CONTINUE
* --- initialisation du terminal ----------------------- ( s.p. DEVISE)
CF...
      IF(COUNT.GT.0) RETURN
      COUNT=1
CF...
      NPIX  = 1
      DELTAX = 0
      DELTAY = 0
*      scale factor of X,Y char BOX to get correct char height
      XSCALE = 0.98
      YSCALE = 1.7
*      shift factor of Y char BOX to get correct char position
      YSHIFT = 0.30
**
      CALL FSINIT
*     CALL DSOPEN(1,1,'*       ',6,DEVOPT,0,0)
*     CALL DSUSE(1,1)
*     CALL DSOPEN(2,4,'*       ',0,DEVOPT,1,'MODULEF ')
*     CALL DSUSE(1,2)
      CALL GSCLR
C
*     Check the terminal
      CALL FSQURY(0,1,18,IGSI)
      IFAMILY  = IGSI(1)
      NROWS    = IGSI(3)
      NCOLUMNS = IGSI(4)
      CALL FSQURY(2,1,21,IGSI)
      INTERACT = IGSI(2)
      XNPELS   = IGSI(3)
      YNPELS   = IGSI(4)
      XDPEL    = 1000./IGSI(5)
      YDPEL    = 1000./IGSI(6)
      NXCELL   = IGSI(7)
      NYCELL   = IGSI(8)
      NCOLORS  = IGSI(9)
      ICHOICE  = IGSI(11)
      LOCATOR  = IGSI(12)
      IPICK    = IGSI(13)
*
      DPIX    = AMIN1(XDPEL,YDPEL)
      EPAIS   = DPIX
      CPIX    = DPIX/10.
*     NMFLD   = number of alfanumeric fieds on screen
      NMFLD   = 1
      SIZEX   = (XNPELS-4)*XDPEL
      SIZEY   = (YNPELS - NMFLD*NYCELL-4)*YDPEL
      XMIN    = 0.
      XMAX    = SIZEX/10.
      YMIN    = 0.
      YMAX    = SIZEY/10.
*          Define graphic field
      CALL GSFLD(2,1,NROWS-NMFLD,NCOLUMNS)
      CALL GSQPS(WW,HH)
**    WRITE(ICON,*)'WW,HH ',WW,HH
      XWDX = 2.*WW/XNPELS
      YWDY = 2.*HH/(YNPELS - NMFLD*NYCELL)
      CALL GSVIEW(XWDX,WW-XWDX,YWDY,HH-YWDY)
      CALL GSQVIE(DX1,DX2,DY1,DY2)
**    WRITE(ICON,*)'VPX1,VPX2,VPY1,VPY2',DX1,DX2,DY1,DY2
      CALL GSUWIN(XMIN,XMAX,YMIN,YMAX)
      CALL GSQWIN(W1,W2,W3,W4)
*     CALL GSCLP(1)
*          Define alphanumeric field (MSG  areas)
      CALL GDDMSG(1,' ',NROWS,ROUT,COUT)
*          Load GDDM fonts
***   CALL GSLSS(2,'ADMUVDRP',65)
      CALL GSCM(3)
***l  CALL GSCS(65)
***l  CALL GSQSSD(2,65,1,XLX)
***l  XTAILLE = XLX * TAILLE
      TAILLE  = NYCELL*YDPEL/10.
      XTAILLE = XSCALE*NXCELL*XDPEL/10.
      XLX     = XTAILLE/TAILLE
      CALL GSCB(XTAILLE,TAILLE)
*          Default line width
      CALL GSFLW(1.)
*          Default color
      COLOR = 1
      OLD_COLOR = COLOR
      CALL GSPAT(16)
      CALL GSCOL(IBMCOL(COLOR))
*          Set opaque mode
      CALL GSBMIX(2)
      CALL GSMIX(2)
      CALL GSSEG(1)
      RETURN
 
    2 CONTINUE
* --- definitions des caracteristiques graphiques -------- (s.p. LIGH3)
C        I1 = INTENSITEE
C        I2 = CLIGNOTEMENT
C        I3 = COULEUR
* ---------------------------------------------------------------------
      IF(I1.GE.0)THEN
        INTENS=I1
      ENDIF
      IF(STEREO.AND.I2.GE.0)THEN
        COTE=I2
C       FAIRE LE CHANGEMENT DE COULEUR AD_HOC
      ENDIF
      IF(I3.GE.0)THEN
        COLOR = MOD(I3,NCOLORS)
        IF(COLOR.NE.OLD_COLOR) THEN
          OLD_COLOR=COLOR
        ENDIF
        CALL GSCOL(IBMCOL(COLOR))
      ENDIF
      RETURN
 
    3 CONTINUE
* --- definitions des traits (type trace des ligne)--(s.p. DRAW3,THICK)
C        I1    = TYPE TRACE
C        V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
* ---------------------------------------------------------------------
      IF(V1(1).LT. 0.)GOTO 3001
      EPAIS = V1(1)
      NPIX  = EPAIS/DPIX
*     write(2,*) 'epais',EPAIS,'dpix',DPIX,'npix',NPIX,'cpix',CPIX
3001  CONTINUE
      TYPE=I1
      IF(I1.LE.-1)RETURN
      TYPE=MIN(I1,4)
      IF(TYPE.EQ.0)CALL GSLT(0)
      IF(TYPE.EQ.1)CALL GSLT(1)
      IF(TYPE.EQ.2)CALL GSLT(3)
      IF(TYPE.EQ.3)CALL GSLT(2)
      IF(TYPE.EQ.4)CALL GSLT(5)
      RETURN
 
    4 CONTINUE
* --- trace d'un segment de droite ---------------------- (s.p. LIN2TO)
C        V1,V2  EXTREMITEES DE LA LIGNE (REAL)
* ---------------------------------------------------------------------
*     IF(TYPE.LT.0.OR.COLOR.EQ.0)  RETURN
      IF(TYPE.LT.0)  RETURN
**
      X1 = V1(1)
      Y1 = V1(2)
      X2 = V2(1)
      Y2 = V2(2)
      DXX = X2-X1
      DYY = Y2-Y1
      DLL = SQRT(DXX*DXX + DYY*DYY)
 
      IF(FACETTE.EQ.1) THEN
CF... SE E' ANDATO NELL'ISTRUZIONE (9) E SE I1=1 ALLORA SARA' FACETTE=1
CF
         ICNT=ICNT+1
         IF(ICNT.EQ.1) THEN
            CALL GSMOVE(X1,Y1)
            CALL GSLINE(X2,Y2)
         ELSE
            CALL GSLINE(X2,Y2)
            ENDIF
         RETURN
       ELSE
         IF(NPIX.LE.1) THEN
            CALL GSMOVE(X1,Y1)
            CALL GSLINE(X2,Y2)
            RETURN
         ELSE
            IF(DLL.LT.0.005) THEN
               CALL GSMOVE(X1,Y1)
               RETURN
               ENDIF
            BB =  DXX / DLL
            AA = -DYY / DLL
            NPX2 = NPIX/2
            IF(2*NPX2.EQ.NPIX) THEN
                DPIXOR = (2*NPX2-1)*CPIX/2.
              ELSE
                DPIXOR = NPX2*CPIX
                ENDIF
            X1S = X1 + AA*DPIXOR
            X2S = X2 + AA*DPIXOR
            Y1S = Y1 + BB*DPIXOR
            Y2S = Y2 + BB*DPIXOR
            DO  40 IL=1,NPIX
               CALL GSMOVE(X1S,Y1S)
               CALL GSLINE(X2S,Y2S)
               X1S = X1S - AA*CPIX
               X2S = X2S - AA*CPIX
               Y1S = Y1S - BB*CPIX
               Y2S = Y2S - BB*CPIX
 40            CONTINUE
            CALL GSMOVE(X2,Y2)
            ENDIF
         END IF
      RETURN
 
    5 CONTINUE
* --- trace d'un texte ----------------------------------- (s.p. TXT2D)
C        I1 = NOMBRE DE CARACTERES
C        V1 = POSITION DU TEXTE
C        STRING = TEXT
* ---------------------------------------------------------------------
*     IF(TYPE.LT.0.OR.COLOR.EQ.0)RETURN
      IF(TYPE.LT.0) RETURN
      XTLLE = XTAILLE
C       Check if markers
      IF(I1.EQ.1.AND.STRING(1:1).EQ.'+') THEN
         CALL DRW$MARKSEG(V1(1),V1(2), 0.,XTLLE,1.)
         CALL DRW$MARKSEG(V1(1),V1(2),90.,XTLLE,1.)
      ELSEIF(I1.EQ.1.AND.STRING(1:1).EQ.'x') THEN
         CALL DRW$MARKSEG(V1(1),V1(2), 45.,XTLLE,1.)
         CALL DRW$MARKSEG(V1(1),V1(2),135.,XTLLE,1.)
      ELSEIF(I1.EQ.1.AND.STRING(1:1).EQ.'X') THEN
         CALL DRW$MARKSEG(V1(1),V1(2), 45.,1.4*XTLLE,2.5)
         CALL DRW$MARKSEG(V1(1),V1(2),135.,1.4*XTLLE,2.5)
      ELSEIF(I1.EQ.1.AND.STRING(1:1).EQ.'*') THEN
         CALL DRW$MARKSEG(V1(1),V1(2),  0.,XTLLE,1.)
         CALL DRW$MARKSEG(V1(1),V1(2), 60.,XTLLE,1.)
         CALL DRW$MARKSEG(V1(1),V1(2),120.,XTLLE,1.)
      ELSEIF(I1.EQ.1.AND.STRING(1:1).EQ.'.') THEN
         CALL DRW$MARKCIR(V1(1),V1(2),XTLLE,1)
      ELSEIF(I1.EQ.1.AND.STRING(1:1).EQ.'o') THEN
         CALL DRW$MARKCIR(V1(1),V1(2),XTLLE,2)
      ELSEIF(I1.EQ.1.AND.STRING(1:1).EQ.'O') THEN
         CALL DRW$MARKCIR(V1(1),V1(2),XTLLE,3)
      ELSEIF(I1.EQ.1.AND.STRING(1:1).EQ.'0') THEN
         CALL DRW$MARKCIR(V1(1),V1(2),XTLLE,2)
         CALL DRW$MARKSEG(V1(1),V1(2), 60.,XTLLE,1.)
      ELSE
C       TEXTE NORMAL EN
C                X= V1(1) - TAILLE_X*DELTAX
C                Y= V1(2) - TAILLE_Y*DELTAY
C        AVEC TAILLE_X ET TAILLE_Y ENCOMBREMENT DU TEXTE EN X ET EN Y .
        X1=V1(1)-TAILLE*XLX * I1 * DELTAX
        Y1=V1(2)-TAILLE * (YSHIFT+DELTAY/YSCALE)
***l    CALL GSCS(65)
        CALL GSCHAR(X1,Y1,I1,STRING)
      ENDIF
      RETURN
 
    6 CONTINUE
* --- debut as d'une zone designable --------------------- (s.p. DEBAS)
C     I1 = NOM
* ---------------------------------------------------------------------
      RETURN
 
    7 CONTINUE
* --- fin as d'une zone designable ----------------------- (s.p. FINAS)
      RETURN
 
    8 CONTINUE
* --- caracteristique de trace du texte ----------------- (s.p. DRW3TX)
C        V1(1) = TAILLE DU TEXTE EN CENTIMETRES
C        V2(1) = SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
* ---------------------------------------------------------------------
      IF(V1(1).LT.0.) GO TO 80
      CALL GSCM(3)
      TAILLE  = V1(1)*YSCALE
      XTAILLE = TAILLE*XLX
      CALL GSCB(XTAILLE,TAILLE)
 80   CONTINUE
*
      ANGLE=V2(1)*3.141592653/2.0
      DX=COS(ANGLE)
      DY=SIN(ANGLE)
      CALL GSCA(DX,DY)
      DDX=-DY
      DDY=DX
****  CALL GSCH(DDX,DDY)
      RETURN
 
    9 CONTINUE
* --- debut d'une facette (beginpanel) ------------------ (s.p. DEBFAC)
CF...
      ICNT  = 0
      IF(FACETTE.EQ.1.AND.I1.EQ.1) THEN
*        Close previous facette
         CALL GSENDA
*        Start a hole
         CALL GSCOL(IBMCOL(0))
         KFILL = 0
         CALL GSPAT(16)
         CALL GSAREA(0)
      ELSEIF(FACETTE.EQ.1.AND.I1.EQ.0) THEN
*        Close previous facette
         CALL GSENDA
*        Start a facette
         CALL GSCOL(IBMCOL(COLOR))
         KFILL = 1
         CALL GSPAT(16)
         CALL GSAREA(0)
      ELSEIF(FACETTE.EQ.0.AND.I1.EQ.1) THEN
*        Start a hole
         CALL GSCOL(IBMCOL(0))
         KFILL = 0
         CALL GSPAT(16)
         CALL GSAREA(0)
         FACETTE = 1
      ELSE
*        Start a facette
         CALL GSCOL(IBMCOL(COLOR))
         KFILL = 1
         CALL GSPAT(16)
         CALL GSAREA(0)
         FACETTE = 1
         END IF
      RETURN
 
   10 CONTINUE
* --- fin de facette  (endpanel) ------------------------ (s.p. FINFAC)
* ...
      IF(FACETTE.EQ.1) THEN
         FACETTE = 0
         CALL GSENDA
      END IF
* ...
      RETURN
 
   11 CONTINUE
* --- clean de l'ecran ----------------------------------- (s.p. CLEAN)
      CALL GSCLR
      CALL GSSEG(1)
      RETURN
 
   12 CONTINUE
* --- affichage d'un segment --------------------- (s.p. DSPLAY,HIGHLT)
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
* ---------------------------------------------------------------------
      CALL FSFRCE
****  CALL ASREAD(U1,U2,U3)
      RETURN
 
   13 CONTINUE
* --- ouverture d'un segment ----------------------------- (s.p. OPENG)
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
* ---------------------------------------------------------------------
      RETURN
 
   14 CONTINUE
* --- fermeture d'un segment ---------------------------- (s.p. CLOSEG)
      CALL ASREAD(U1,U2,U3)
      RETURN
 
   15 CONTINUE
* --- destruction d'un segment ---------------------------- (s.p. KILL)
C       ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
* ---------------------------------------------------------------------
      RETURN
 
   16 CONTINUE
* --- effacement d'un segment --------------------------- (s.p. REMOVG)
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
* ---------------------------------------------------------------------
      CALL GSCLR
*     CALL GSSEG(1)
      RETURN
 
   17 CONTINUE
* --- demande de la taile de l'ecran --------------------- (s.p.SZSCRN)
C     TAILLE DE L'ECRAN EN CM. (XMIN,XMAX,YMIN,YMAX)
* ---------------------------------------------------------------------
      V1(1) = XMIN
      V1(2) = XMAX
      V1(3) = YMIN
      V1(4) = YMAX
      RETURN
 
   18 CONTINUE
* --- test d'existence d'un segment --------------------- (s.p. INQEXS)
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C        RENVOIE DANS I2 :  0 SI NOM EXISTE
C                          #0 SI NOM N'EXISTE PAS
* ---------------------------------------------------------------------
      RETURN
 
   19 CONTINUE
* --- liste des segments existents ---------------------- (s.p. INQNXS)
C        ---   RENVOIE LE NOM DU SEGMENT SUIVANT   ------------------
C        EN ENTREE :
C        I1 = 1 INITIALISATION DE LA RECHERCHE DES NOMS
C        I1 = 0 NOM SUIVANT
C        EN SORTIE :
C        I2 = 0 SI LA CLE SUIVANTE  XISTE
C        I2 = 1 S'IL N|Y A PLUS DE CLE
C        ICH(1)..(3)  = NOM DE LA CLE
* ---------------------------------------------------------------------
      RETURN
 
   20 CONTINUE
* --- mise a jour de l'ecran ---------------------------- (s.p. UPDATE)
***   CALL FSFRCE
      CALL ASREAD(U1,U2,U3)
      RETURN
 
   21 CONTINUE
* --- fermeture du peripherique ------------------------- (s.p. ENDDEV)
      CALL FSALRM
      CALL FSTERM
C     ================
      COUNT = 0
C     ================
      RETURN
 
   22 CONTINUE
* --- passage en mode stereo ---------------------------- (s.p. STEREO)
C     STEREO  I1 = 1 (OUI) I1 = 0 (NON)
* ---------------------------------------------------------------------
      RETURN
 
   23 CONTINUE
* --- couleur courante ---------------------------------- (s.p. INQCOL)
C
C     RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE  R,V,B COURANT
* ---------------------------------------------------------------------
       V1(1) = R(COLOR)
       V2(1) = V(COLOR)
       V3(1) = B(COLOR)
       RETURN
 
   24 CONTINUE
* --- forcer la couleur courante ------------------------ (s.p. SETCOL)
C     IN:
C             V1(1),V2(1),V3(1)
C              FORCE V1(1),V2(1),V3(1) [0...1] COMME COULEUR COURANTE
C         COLOR = COULEUR COURANTE
* ---------------------------------------------------------------------
 
      RR = V1(1)
      VV = V2(1)
      BB = V3(1)
      DD = 1.E+70
        DO 240 IC=0,NCOLORS-1
          RRIC = RR-R(IC)
          VVIC = VV-V(IC)
          BBIC = BB-B(IC)
          DD1 = RRIC*RRIC + VVIC*VVIC + BBIC*BBIC
          DD1 = SQRT(DD1)
          DD2 = MAX(ABS(RRIC),ABS(VVIC),ABS(BBIC))
          DD3 = (ABS(RRIC)+ABS(VVIC)+ABS(BBIC))
          IF(DD3.GT.1.E-68) DD3=DD3/3.
          DD1 = MIN(DD1,DD2,DD3)
          IF(DD1.LT.DD)THEN
            COLOR = IC
            DD = DD1
            ENDIF
  240   CONTINUE
        OLD_COLOR = COLOR
        CALL GSCOL(IBMCOL(COLOR))
      RETURN
C
   25 CONTINUE
* --- nombre de couleurs -------------------------------- (s.p. INBCOL)
C     RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
* ---------------------------------------------------------------------
      I1 = NCOLORS
      RETURN
 
   26 CONTINUE
* --- definir une table de couleurs --------------------- (s.p. SETTBC)
C             IN:
C              V1(1:I2-I1+1),V2(1:I2-I1+1),V3(1:I2-I1+1),I1,I2
C             OUT:
C              I3
C             FORCE V1(1:I2-I1+1),V2(1:I2-I1+1),V3(1:I2-I1+1) [0..1] DAN
C                   ENTRE LES INDICES I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NCOLORS-1
C             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3#0
* ---------------------------------------------------------------------
C       PRINT*,'PERGPR TABLE DE COULEUR NON MODIFIABLE'
        I3=-1
      RETURN
 
   27 CONTINUE
* --- nombre de couleurs et table ----------------------- (s.p. INQTBC)
C             IN:
C               I1,I2
C             OUT
C               V1(1:I2-I1+1),V2(1:I2-I1+1),V3(1:I2-I1+1)
C             RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES I1 ET I2 IN
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NCOLORS-1
C             ON RENVOIE I2-I1+1 VALEURS
C             REMARQUE: POUR I1=0 ON A LA COULEUR DU FOND
* ---------------------------------------------------------------------
       J=0
       DO 270 I=I1,I2
         J=J+1
         V1(J)=R(I)
         V2(J)=V(I)
         V3(J)=B(I)
  270 CONTINUE
      RETURN
 
   28 CONTINUE
* --- clip hard sur le rectangle defini par V1(1:4) ----- (s.p. ????  )
C        V1(1:4)
CF...
      IF(I1.EQ.0) THEN
         CALL GSSVL(XMIN,XMAX,YMIN,YMAX)
      ELSE IF(I1.EQ.1) THEN
         CALL GSSVL(V1(1),V1(2),V1(3),V1(4))
      ENDIF
CF...
      RETURN
 
   29 CONTINUE
* --- effacement selectif ------------------------------- (s.p. INQFAC)
C     I1 = 0 SI EFFACEMENT SELECTIF
* ---------------------------------------------------------------------
CF... I1 = 1
      I1 = 0
      RETURN
 
   30 CONTINUE
* --- existence d'entree -------------------------------- (s.p. INQCUR)
C     I1 = 0 SI EXISTE DES ENTREES
* ---------------------------------------------------------------------
      I1 = 0
      RETURN
   31 CONTINUE
* --- qualite maximale des textes ----------------------- (s.p. INQMQT)
C     I1 = 0 SI QUALITE MAX DU TEXT EST HARD_WARE
C     I1 = 1 SI QUALITE MAX DU TEXT EST SOFT_WARE
* ---------------------------------------------------------------------
      I1 = 0
      RETURN
 
   32 CONTINUE
* --- centrage du texte --------------------------------- (s.p. CTRTXT)
C     CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
* ---------------------------------------------------------------------
      DELTAX = V1(1)
      DELTAY = V1(2)
      RETURN
 
   33 CONTINUE
* --- inquire du nombre maxi de segments geres---------- ( s.p. INQSGM)
C         OUT: I1=NOMBRE MAXI DE SEGMENTS GERES ( 0= AUCUN )
C     SI I1 >0 CELA SIGNIFIE QUE L'ON GERE CORRECTEMENT TOUTES LES INSTR
C                                                       ======
C                   12   DSPLAY
C                   13   OPENG
C                   14   CLOSEG
C                   15   KILL
C                   16   REMOVG
C                   18   INQEXS
C                   19   INQNXS
* ---------------------------------------------------------------------
       I1=0
      RETURN
 
   34 CONTINUE
* --- renvoie de le numero de la couleur courante ------ ( s.p. INQNCO)
C     I1 = NUMERO DE LA COULEUR COURANTE
* ---------------------------------------------------------------------
      I1=COLOR
      RETURN
 
   35 CONTINUE
* --- Hardcopy   --------------------------------------- ( s.p. HARDCP)
c               ( i1 =choix du hard  1 | 2 , i2 = choix couleur/nb)
C     SCREEN HARDCOPY
* ---------------------------------------------------------------------
      CALL HRDCIBM
      RETURN
 
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
