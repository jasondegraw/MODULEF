      SUBROUTINE PERIFP(ICODOP,V1,V2,V3,I1,I2,I3,ICH,STRING)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3GE+++
C  BUT : DEFINIR LES ACTIONS POUR UN PERIPHERIQUE TABLE TRACANTE A
C  ---   COMMANDES HP-GL.
C        EXEMPLES: ROLAND-DG DXY-990; HP-7550A;
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     TABLE DE COULEUR
C                   R     V      B   COLOR  BILAN
C         BLANC     0     0      0     0      0
C         NOIR      1     1      1     1      90
C         ROUGE     1     0      0     2      50
C         VERT      0     1      0     3      30
C         BLEU      0     0      1     4      10
C         ORANGE    1     1      0     5      80
C         MARRON    1     0      1     6      60
C         MAUVE     0     1      1     7      40
C         ROSE      1     0.5    0.5   8      70
C----------------------------------------------------------------------
C
      SAVE
      CHARACTER *(*)STRING
      DIMENSION V1(*),V2(*),V3(*)
      LOGICAL FAC
C     TERMINATEUR
      CHARACTER*1 ETX,CHAR
      CHARACTER*2 PAPIER
      CHARACTER*20 FILNOM
      character*4 extend
C     TABLE DE COULEUR
      INTEGER TYPE,COLOLD,COLOR,BILAN(0:8)
      DIMENSION CM(2,2),TAB(2,2),ICH(100)
      DIMENSION R(0:8),V(0:8),B(0:8)
      integer long
C
C-----------------------------------------------------------------------
C
C     LIMITES ABSOLUES POUR TYPE DE PAPIER (FENETRE DE DESSIN)
C     EN CM    ---- A3 -----   ---- A4 -----
      DATA CM/ 39.925,27.175 , 27.175,19.000/
C     EN UNITES TRACEUR
      DATA TAB/15970.,10870.,10870.,7600./
      DATA NBCOLO/8/
      DATA R/0.,1.,1.,0.,0.,1.,1.,0.,1./
      DATA V/0.,1.,0.,1.,0.,1.,0.,1.,.5/
      DATA B/0.,1.,0.,0.,1.,0.,1.,1.,.5/
      DATA BILAN/0,90,50,30,10,80,60,40,70/
C
C     FORMATS
1101  FORMAT (1X,A2,F5.1,';')
1200  FORMAT (1X,A2,F10.0,',',F10.0,';')
1400  FORMAT (1X,A2,F10.0,',',F10.0,',',F10.0,',',F10.0,';')
1203  FORMAT (1X,A2,F10.3,',',F10.3,';')
C     FORMAT TRACE
3000  FORMAT (1X,A2,I1,A3,F10.0,',',F10.0,';')
5000  FORMAT (1X,A2,I1,A,F10.0,',',F10.0,';',A2,F10.0,',',F10.0,';')
6000  FORMAT (1X,A2,I1,A6,A1,A3,F10.0,',',F10.0,A4)
9999  FORMAT (' INTRUCTION NR.',I3)
C
C
C     ----------------------------------------------------------------
C     ------------          AIGUILLAGE GENERAL            ------------
C     ----------------------------------------------------------------
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),ICODOP
c                                {interrogation du device}
      if(icodop.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    icodop.eq.-1)then
          call wchari(i1,'TABLE TRACANTE A COMMANDE HP-GL')
          return
c                                       { definition des parametre d'app
        elseif(icodop.eq.-2)then
          string(1:7)='scratch'
          ich(2)=long
          call rchars('nom du fichier de sortie?',string,ich(2))
          call rintg('TYPE DE PAPIER (A3=1,A4=2)?',ich(1),1,2)
          return
c                                       { parametres par defauts ( sans
        elseif(icodop.eq.-3)then
          string(1:7)='scratch'
          ich(2)=7
          ich(1)=2
          return
        endif
      endif
      PRINT*,' %% ERREUR PERIFP : TABLE OPERATION : ',ICODOP,
     &       ' INCONNUE '
      RETURN
1     CONTINUE
c     ich(1)=type de papier
c     ich(2)=longueur de string
      long=ich(2)
      filnom=string(1:long)
      itypap=ich(1)
C         ---   INITIALISATION   --------------------------------------
            IMPRIM=IINFO('I')
            lect=IINFO('L')
C           CREATION D'UN FICHIER 
            call getunf(ietiq,filnom,' ')
C         DEFINITION DU TERMINATEUR DES LABELS (END-OF-TEXT) (CODE ASCII
          ETX='^'
C         COMMANDE DEFAULT
C         DEFINITION DE LA COULEUR DE DEFAULT
C         PLUME NOIR
          COLOLD = 1
          COLOR = 1
          FAC = .FALSE.
C         TYPE DE TRAIT ET EPAISSEUR DE LA PLUME (EN MM)
C         TRAITS CONTINUS NORMAUX (TYPE=0)
          TYPE =  0
C         EPAISSEUR 0.3 MM
          EPAIS = 0.3
          DELTAX = 0
C
          DELTAY = 0
C         TAILLE DES CARACTERES - HAUTEUR (EN CM)
          VT = 0.285*(1.*(2-ITYPAP)+0.80*(ITYPAP-1))
          RAPPOR = 0.187/0.285
C         DIRECTION DES CARACTERES
          SENS=0.
          OLDSEN=SENS
C         TAILLE DES MATRICES D'ECRAN :
          NXX = TAB(1,ITYPAP)
          NYY = TAB(2,ITYPAP)
C         RAPPORT PIXELS / CM.
          CX = 400
          CY = 400
          WRITE(IETIQ,*) 'DF;IN;DT',ETX,';SP',COLOR,';PT',EPAIS,
     &                        ';LT;DR1,0;CA 34;VS 15;'
          WRITE (IETIQ,1400) 'IP',0.,0.,TAB(1,ITYPAP),TAB(2,ITYPAP)
          WRITE (IETIQ,1203) 'SI',VT*RAPPOR,VT
      RETURN
 
2     CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   CARACTERISTIQUES GRAPHIQUES  -------------------------
C        I1 = INTENSITEE
C        I2 = CLIGNOTEMENT
C        I3 = COULEUR
         COLOR = IABS(I3)
         IF (COLOR.NE.COLOLD) THEN
            IF (COLOR.GE.1) THEN
C              ON CHOISIT PARMI LES NBCOLO PLUMES
102            CONTINUE
               COLOR = COLOR-COLOR/(NBCOLO+1)*NBCOLO
               IF (COLOR.GT.8) GO TO 102
            ENDIF
            COLOLD = COLOR
         ENDIF
      RETURN
 
3     CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   TYPE TRACE DES LIGNES  -------------------------------
C         I1=TYPE TRACE
C         V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
C         ON CHOISIT ENTRE LES 7 MOTIFS DE COURBES
          I1 = IABS(I1)
          TYPE = I1-I1/7*7
          IF (V1(1).GE.0.AND.V1(1).NE.EPAIS)
     &        EPAIS = MIN(MAX(V1(1),5.),0.3)
      RETURN
C
4     CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   TRACE LIGNE   -----------------------------------------
C        V1,V2  EXTREMITEES DE LA LIGNE (REAL)
          IF (TYPE.LT.0.OR.COLOR.EQ.0) RETURN
          X1 = V1(1) * CX
          Y1 = V1(2) * CY
          X2 = V2(1) * CX
          Y2 = V2(2) * CY
          IF(TYPE.EQ.0)THEN
C             TRAIT CONTINU
              WRITE(IETIQ,5000) 'SP',COLOR,
     &                          ';LT;PU',X1,Y1,'PD',X2,Y2
          ELSEIF(TYPE.EQ.1)THEN
C             TRAIT POINTILLE SERRE  ("PITCH" - 0.5%DIST(P2-P1) )
              WRITE(IETIQ,5000) 'SP',COLOR,
     &                          ';LT1,0.3;PU',X1,Y1,'PD',X2,Y2
          ELSEIF(TYPE.EQ.2)THEN
C             TRAIT TIRETE SERRE
              WRITE(IETIQ,5000) 'SP',COLOR,
     &                          ';LT2,0.6;PU',X1,Y1,'PD',X2,Y2
          ELSEIF(TYPE.EQ.3)THEN
C             TRAIT CONTINU POINT
              WRITE(IETIQ,5000) 'SP',COLOR,
     &                          ';LT4,3.0;PU',X1,Y1,'PD',X2,Y2
          ELSEIF(TYPE.EQ.4)THEN
C             TRAIT POINTILLE NON-SERRE
              WRITE(IETIQ,5000) 'SP',COLOR,
     &                          ';LT1,0.8;PU',X1,Y1,'PD',X2,Y2
          ELSEIF(TYPE.EQ.5)THEN
C             TRAIT TIRETE NON-SERRE
              WRITE(IETIQ,5000) 'SP',COLOR,
     &                          ';LT2,1.2;PU',X1,Y1,'PD',X2,Y2
          ELSEIF(TYPE.EQ.6)THEN
C             TRAIT CONTINU DEUX TIRETS
              WRITE(IETIQ,5000) 'SP',COLOR,
     &                          ';LT6,3.0;PU',X1,Y1,'PD',X2,Y2
          ENDIF
      RETURN
 
5     CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C         ---   TEXTE   ----------------------------------------------
C         I1 = NOMBRE DE CARACTERES
C         V1 = POSITION DU TEXTE
C         ICH= TEXT
          IF(TYPE .LT. 0 .OR. COLOR .EQ. 0)RETURN
          X1=V1(1) * CX - I1 * DELTAX
          Y1=V1(2) * CY - DELTAY
          IF (I1.EQ.1) THEN
              WRITE (IETIQ,6000) 'SP',COLOR,
     &                           ';PU;SM',STRING(1:1),';PA',X1,Y1,';SM;'
          ELSE
              WRITE(IETIQ,3000) 'SP',COLOR,';PU',X1,Y1
              WRITE(IETIQ,*) 'LB',STRING(1:I1),ETX
          ENDIF
          RETURN
 
    6 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C         ---   DEBUT DE DESIGNATION D'UNE ZONE   --------------------
C         I1 = NOM
          RETURN
    7 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C         ---   FIN      ---------------------------------------------
          RETURN
 
    8 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C         ---   CARACTERISTIQUE DE TRACE DU TEXTE   ------------------
C         V1(1) = TAILLE DU TEXTE EN CENTIMETRES
C         V2(1) = SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
          IF ( V1(1) .EQ. - 1. ) RETURN
          IF (VT.NE.V1(1)) THEN
              VT = V1(1)*(1.*(2-ITYPAP)+0.80*(ITYPAP-1))
              WRITE(IETIQ,1203) 'SI',VT*RAPPOR,VT
          ENDIF
          SENS=V2(1)*3.14159265*0.5
          IF (SENS.EQ.OLDSEN) RETURN
          PARCOU=COS(SENS)
          ELEVAC=SIN(SENS)
          WRITE(IETIQ,1203) 'DR',PARCOU,ELEVAC
          OLDSEN=SENS
      RETURN
 
    9 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C         ---   DEBUT DE FACETTE   -----------------------------------
          FAC = .TRUE.
          INDX = 0
          RETURN
 
   10 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C         ---   FIN DE FACETTE   -------------------------------------
          FAC = .FALSE.
          RETURN
 
   11 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   CLEAN DE L'ECRAN   -----------------------------------
          RETURN
 
   12 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   DISPLAY DU SEGMENT   ---------------------------------
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
 
   13 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   OPEN DU SEGMENT   ------------------------------------
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
 
   14 CONTINUE
C        ---  CLOSE   -----------------------------------------------
      RETURN
 
   15 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   KILL DU SEGMENT   ------------------------------------
C       ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
 
   16 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   REMOVE DU SEGMENT   ----------------------------------
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
      RETURN
 
   17 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   RENVOIE LES VALEURS DU ONTO DANS V1   ----------------
C       AVEC ONTO  =  TAILLE DE L'ECRAN EN CM. (XMIN,XMAX,YMIN,YMAX)
         V1(1) = 0.
         V1(2) = CM(1,ITYPAP)
         V1(3) = 0.
         V1(4) = CM(2,ITYPAP)
      RETURN
 
   18 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   TESTE SI LE SEGMENT EXISTE   -------------------------
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C        RENVOIE DANS I2 :  0 SI NOM EXISTE
C                          #0 SI NOM N'EXISTE PAS
      RETURN
   19 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   RENVOIE LE NOM DU SEGMENT SUIVANT   ------------------
C        EN ENTREE :
C        I1 = 1 INITIALISATION DE LA RECHERCHE DES NOMS
C        I1 = 0 NOM SUIVANT
C        EN SORTIE :
C        I2 = 0 SI LA CLE SUIVANTE  XISTE
C        I2 = 1 S'IL N|Y A PLUS DE CLE
C        ICH(1)..(3)  = NOM DE LA CLE
      RETURN
 
   20 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   UPDATE DES MODIFICATIONS   ---------------------------
      RETURN
 
   21 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   FERMETURE DU DEVICE   --------------------------------
          WRITE(IETIQ,'(A7)')'SP0;PG;'
          CLOSE (IETIQ)
      RETURN
 
   22 CONTINUE
C        ---   STEREO  I1 = 1 (OUI) I1 = 0 (NON)   ------------------
      RETURN
 
   23 CONTINUE
C        ---   INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE
C        R,V,B COURANT
         V1(1) = R(COLOR)
         V2(1) = V(COLOR)
         V3(1) = B(COLOR)
      RETURN
 
   24 CONTINUE
C     FORCE V1(1),V2(1),V3(1) [0.,1.] COMME COULEUR COURANTE
C     ------------------------------------------------------
          RBIL=(0.5*V1(1)+0.3*V2(1)+0.1*V3(1))*100.
          IBIL=RBIL
          DO 124 IC=0,NBCOLO
              IF (IBIL.NE.BILAN(IC)) GO TO 124
              COLOR=IC
              COLOLD=COLOR
              RETURN
124       CONTINUE
          COLOR=COLOLD
          RETURN
 
25    CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C         ---   INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
          I1 = NBCOLO
          RETURN
 
26    CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C     SETTBC: FORCE V1(1:),V2(1:),V3(1:) [0...1] DANS LA TABLE DE COULEU
C                   ENTRE LES INDICES I1 ET I2 INCLUS
C             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3=-1
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
          I3 = -1
         RETURN
 
27    CONTINUE
C         WRITE (IETIQ,9999) ICODOP
c     INQTBC: RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES
C             I1 ET I2 INCLUS
c             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
        K=0
        IINF = MAX(MIN(I1,I2),0)
        ISUP = MIN(MAX(I1,I2),NBCOLO-1)
        DO 127 I= IINF , ISUP
            K=K+1
            V1(K)=R(I)
            V2(K)=V(I)
            V3(K)=B(I)
127     CONTINUE
      RETURN
 
   28 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---  CLIP HARD  --------------------------------------------
C        V1(1:4)
      RETURN
 
   29 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   INQFAC: I1 = 0 SI EFFACEMENT SELECTIF   --------------
         I1 = 1
      RETURN
 
   30 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   INQCUR: I1 = 0 SI EXISTE DES ENTREES   ---------------
         I1 = 1
      RETURN
 
   31 CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        ---   INQMQT: I1 = 0 SI QUALITE MAX DU TEXT EST HARD_WARE
C                      I1 = 1 SI QUALITE MAX DU TEXT EST SOFT_WARE
         I1 = 1
      RETURN
 
32    CONTINUE
C         WRITE (IETIQ,9999) ICODOP
C        CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
         DELTAX = V1(1)
         DELTAY = V1(2)
      RETURN
 
   33 CONTINUE
C      INQUIRE DU NOMBRE MAXI DE SEGMENTS GERES---------- ( S.P. INQSGM)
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
       I1=0
      RETURN
 
   34 CONTINUE
C     INQNCO : RENVOIE DANS I1 LE NUMERO DE LA COULEUR COURANTE
      I1=COLOR
      RETURN
 
35    CONTINUE
C     HARDCOPY ( I1 =CHOIX  1 | 2 )
      PRINT*,'PAS DE HARD-COPY POUR PERIFP!'
      RETURN
 
36    CONTINUE
C     COMMENTAIRE
      RETURN
      END
