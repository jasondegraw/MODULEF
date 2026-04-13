      SUBROUTINE PERIFQ(INSTRU,V1,V2,V3,I1,I2,I3,ICH,STRING)
      REAL V1(*),V2(*),V3(*)
      INTEGER INSTRU,I1,I2,I3
      CHARACTER*(*) STRING
      INTEGER ICH(*)
C **********************************************************
C BUT : DEFINIR LES ACTIONS POUR UN PERIPHERIQUE
C ---   UTILISANT GKSGRAL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR F.TOUZE LAL AVRIL 1989
C **********************************************************
      SAVE
      INTEGER I,IOP,IFIC,IBID,EXTEND,K,IOS
     *          IOSTAT,KCONID,KWKTYP,KERR,IMESUR,LX,LY,COLOR,
     *          ITYP,IGKTYP,AREA,INDICE,KERROR,KUNITS,IER,
     *          IERR,NBCOL,ICOLA,NBCOLO,J,ICOUL,ICOLOR
      INTEGER FLAGS(13),IOSTAT,IOS
      INTEGER MAXX
      PARAMETER (MAXX=100)
      REAL XX(2),YY(2),PXA(MAXX),PYA(MAXX)
      REAL RX,RY,RXCM,RYCM,RAPPOR,CHX,CHY,PI,DD,RINFO,CR,CG,
     *       CB,DD1,DD2,THICK
      CHARACTER*256 NAMFIL
C
C-----------------------------------------------------------------------
      DATA FLAGS/13*1/,KWKTYP/0/,ITYP/0/,AREA/0/
      DATA PI/3.1415926/
C     ----------------------------------------------------------------
C     ------------          AIGUILLAGE GENERAL            ------------
C     ----------------------------------------------------------------
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     *     23,24,25,26,27,28,29,30,31,32,33,34,35,36),INSTRU
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'GKSGRAL        (entrees possibles)')
          return
c                                       { definition des parametre d'app
        elseif(instru.eq.-2)then
          return
c                                       { parametres par defauts ( sans
        elseif(instru.eq.-3)then
          return
        endif
      endif
      call wchari(instru, ' est une instruction inconnue'
     +            //' %% ERREUR PERIFQ : GKSGRAL ')
      RETURN
C
    1 CONTINUE
C     -------- OUVERTURE DE GKS --------------------------------------
C              A MODIFIER EN FONCTION DU SITE (ICI: VAXLAL)
C
      CALL GQOPS(IOP)
      IF (IOP.EQ.0) THEN
        call wchars('ENTREE DANS GKSGRAL')
        namfil='errgks'
        call getunf(ific,namfil,'.lis')
        CALL GOPKS(IFIC,IBID)
      END IF
C
      IF (IOP.EQ.0.OR.IOP.EQ.1) THEN
        KCONID=1
        IF (KWKTYP.EQ.0) THEN
          kwktyp=4014
          call rintg('TYPE DE LA CONSOLE ? (4014,4107 OU 8601(GPX))'
     +              ,kwktyp,4107,8601)
          IF(KWKTYP.EQ.4014) KWKTYP=101
          IF(KWKTYP.EQ.4107) KWKTYP=121
        ENDIF
        CALL GOPWK (1,KCONID,KWKTYP)
        CALL GACWK (1)
      ENDIF
      THICK=0.1
C
      IF (IOP.EQ.2) THEN
        CALL GACWK (1)
      ENDIF
C
      CALL GSASF(FLAGS)
C
      CALL GQDSP(KWKTYP,KERR,IMESUR,RX,RY,LX,LY)
      RXCM=100.*RX
      RYCM=100.*RY
      RAPPOR=RYCM/RXCM
      CALL GSWN(1,0.,RXCM,0.,RYCM)
      CALL GSVP(1,0.,1.,0.,RAPPOR)
      CALL GSWKWN(1,0.,1.,0.,RAPPOR)
      CALL GSWKVP(1,0.,RX,0.,RX*RAPPOR)
C
      CALL GQCF (KWKTYP,IERR,NBCOL,ICOLA,NBCOLO)
C
      call wchars( 'INITIALISATION GKS TERMINEE')
C
      CALL GSELNT(1)
      CALL GCLRWK(1,1)
      CALL GSTXFP(1,0)
      CALL GSCHSP(0.)
      RETURN
C
    2 CONTINUE
C   ---------- CARACTERISTIQUES GRAPHIQUES  --------------------------
C              I1 = INTENSITEE
C              I2 = CLIGNOTEMENT
C              I3 = COULEUR
C
      COLOR=I3
      CALL GSTXCI (COLOR)
      CALL GSPLCI (COLOR)
      CALL GSFACI (COLOR)
      RETURN
C
    3 CONTINUE
C   ---------- TYPE TRACE DES LIGNES  --------------------------------
C              I1    = TYPE TRACE
C              V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
C
      IF(I1.NE.ITYP)THEN
        ITYP=I1
        IF (ITYP.EQ.0) THEN
          IGKTYP=1
        ELSEIF (ITYP.EQ.1) THEN
          IGKTYP=3
        ELSEIF (ITYP.EQ.2) THEN
          IGKTYP=2
        ELSEIF (ITYP.EQ.3) THEN
          IGKTYP=4
        ELSE
          IGKTYP=1
        END IF
      END IF
      CALL GSLN(IGKTYP)
      IF(V1(1).NE.THICK)THEN
        THICK=V1(1)
      ENDIF
      RETURN
C
    4 CONTINUE
C   ---------- TRACE LIGNE   -----------------------------------------
C              V1,V2  EXTREMITEES DE LA LIGNE (REAL)
C
      IF(ITYP.LT.0) RETURN
      IF(AREA.EQ.0)THEN
        XX(1)=V1(1)
        YY(1)=V1(2)
        XX(2)=V2(1)
        YY(2)=V2(2)
        CALL GSELNT(1)
        CALL GPL(2,XX,YY)
      ELSE
        INDICE=INDICE+1
        PXA(INDICE)=V1(1)
        PYA(INDICE)=V1(2)
      ENDIF
      RETURN
C
    5 CONTINUE
C   ---------- TEXTE   -----------------------------------------------
C              I1 = NOMBRE DE CARACTERES
C              V1 = POSITION DU TEXTE
C              STRING = TEXT
C
      CALL GSELNT(1)
      CALL GTX(V1(1),V1(2),STRING(1:I1))
      RETURN
C
    6 CONTINUE
C   ---------- DEBUT DE DESIGNATION D'UNE ZONE   ---------------------
C              I1 = NOM
C
      RETURN
C
    7 CONTINUE
C   ---------- FIN  --------------------------------------------------
C
      RETURN
C
    8 CONTINUE
C   ---------- CARACTERISTIQUE DE TRACE DU TEXTE   -------------------
C              V1(1) = TAILLE DU TEXTE EN CENTIMETRES
C              V2(1) = SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C
      IF(V1(1).LE.0.)RETURN
      CALL GSCHH(1.5*V1(1))
      CHX=-SIN(V2(1)*PI/2.)
      CHY=COS(V2(1)*PI/2.)
      CALL GSCHUP(CHX,CHY)
      RETURN
C
    9 CONTINUE
C   ---------- DEBUT DE FACETTE   ------------------------------------
C
C       AREA=.TRUE.
      AREA=1
      INDICE=0
      RETURN
C
   10 CONTINUE
C  ----------- FIN DE FACETTE    -------------------------------------
C
C       AREA=.FALSE.
      AREA=0
      IF(INDICE.LE.2)RETURN
      CALL GSELNT (1)
      CALL GSFAIS (1)
      CALL GFA (INDICE,PXA,PYA)
      RETURN
C
   11 CONTINUE
C  ----------- CLEAN DE L'ECRAN   ------------------------------------
C
      CALL GCLRWK(1,1)
      CALL GSTXFP(1,0)
      CALL GSCHSP(0.)
      RETURN
C
   12 CONTINUE
C  ----------- DISPLAY DU SEGMENT   ----------------------------------
C              ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C
      RETURN
C
   13 CONTINUE
C  ----------- OPEN DU SEGMENT   -------------------------------------
C              ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C
      RETURN
C
   14 CONTINUE
C  ----------- CLOSE   -----------------------------------------------
C
      RETURN
C
   15 CONTINUE
C  ----------- KILL DU SEGMENT   -------------------------------------
C              ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C
      RETURN
C
   16 CONTINUE
C  ----------- REMOVE DU SEGMENT   -----------------------------------
C              ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C
      RETURN
C
   17 CONTINUE
C  ----------- RENVOIE LES VALEURS DU ONTO DANS V1   -----------------
C              ONTO = TAILLE DE L'ECRAN EN CM.(XMIN,XMAX,YMIN,YMAX)
C
      CALL GQDSP (KWKTYP,KERROR,KUNITS,RX,RY,LX,LY)
      V1(1) = 0.
      V1(2) =100.*RX
      V1(3) = 0.
      V1(4) =100.*RY
      RETURN
C
   18 CONTINUE
C  ----------- TESTE SI LE SEGMENT EXISTE   --------------------------
C              ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C              RENVOIE DANS I2 :  0 SI NOM EXISTE
C                                #0 SI NOM N'EXISTE PAS
      i2=-1
      RETURN
C
   19 CONTINUE
C  ----------- RENVOIE LE NOM DU SEGMENT SUIVANT   -------------------
C              EN ENTREE :
C              I1 = 1 INITIALISATION DE LA RECHERCHE DES NOMS
C              I1 = 0 NOM SUIVANT
C              EN SORTIE :
C              I2 = 0 SI LA CLE SUIVANTE EXISTE
C              I2 = 1 S'IL N'Y A PLUS DE CLE
C              ICH(1)..(3)  = NOM DE LA CLE
C
      i2=1
      RETURN
C
   20 CONTINUE
C  ----------- UPDATE DES MODIFICATIONS   ----------------------------
      RETURN
C
   21 CONTINUE
C  ----------- FERMETURE DU DEVICE   ---------------------------------
C
      CALL GDAWK(1)
      CALL GCLWK(1)
      RETURN
C
   22 CONTINUE
C  ----------- STEREO  I1 = 1 (OUI) I1 = 0 (NON)   -------------------
C
      RETURN
C
   23 CONTINUE
C  ----------- INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE -----
C                      R,V,B COURANT
C
      CALL GQCR (1,COLOR,1,IER,V1(1),V2(1),V3(1))
      RETURN
C
   24 CONTINUE
C  ----------- SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME ---------
C                      COULEUR COURANTE
C
      CALL GQCF (KWKTYP,IERR,NBCOL,ICOLA,NBCOLO)
      DD=RINFO('GRAND')
      DO 150 J=0,NBCOLO-1
        CALL GQCR(1,J,1,IER,CR,CG,CB)
        DD1=(CR-V1(1))**2+(CG-V2(1))**2+(CB-V3(1))**2
        DD1=SQRT(DD1)
        DD2=MAX(ABS(CR-V1(1)),ABS(CG-V2(1)),ABS(CB-V3(1)))
        DD1=MIN(DD1,DD2)
        IF(DD1.LT.DD)THEN
          ICOUL=J
          DD=DD1
        ENDIF
  150 CONTINUE
      CALL GSTXCI(ICOUL)
      CALL GSPLCI(ICOUL)
      CALL GSFACI(ICOUL)
      RETURN
C
   25 CONTINUE
C  ----------- INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS ---------
C                      POSSIBLES
C
      I1 = NBCOLO
      RETURN
C
   26 CONTINUE
C     SETTBC: IN:
C              V1(1:),V2(1:),V3(1:),I1,I2
C             OUT:
C              I3
C             FORCE V1(1:),V2(1:),V3(1:) [0..1] DANS LA TABLE DE COULEUR
C                   ENTRE LES INDICES I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3#0
      I3=0
      K=0
      DO 200 ICOLOR=I1,I2
        K=K+1
        CALL GSCR (1,ICOLOR,V1(K),V2(K),V3(K))
  200 CONTINUE
      RETURN
C
   27 CONTINUE
C     INQTBC: IN:
C               I1,I2
C             OUT
C               V1(1:),V2(1:),V3(1:)
C             RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES
C             I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
C             ON RENVOIE I2-I1+1 VALEURS
C             REMARQUE: POUR I1=0 ON A LA COULEUR DU FOND
      K=0
      DO 300 ICOLOR=I1,I2
        K=K+1
        CALL GQCR (1,ICOLOR,1,IERR,V1(K),V2(K),V3(K))
  300 CONTINUE
      RETURN
C
   28 CONTINUE
C  ----------- CLIP HARD  --------------------------------------------
C
      RETURN
C
   29 CONTINUE
C  ----------- INQFAC: I1 = 0 SI EFFACEMENT SELECTIF   ---------------
C
      IF (KWKTYP.EQ.101) THEN
        I1 = 1
      ELSE
        I1= 0
      END IF
      RETURN
C
   30 CONTINUE
C  ----------- INQCUR: I1 = 0 SI EXISTE DES ENTREES   ----------------
C
      I1 = 0
      RETURN
C
   31 CONTINUE
C  ----------- INQMQT: I1 = 0 SI QUALITE MAX DU TEXT EST HARD_WARE ---
C                      I1 = 1 SI QUALITE MAX DU TEXT EST SOFT_WARE
C
      I1 = 1
      RETURN
C
   32 CONTINUE
C  ----------- CTRTXT CENTRAGE DES TXTC  V1(1)=DELTAX, V(2)=DELTAY ---
C
      RETURN
C
   33 CONTINUE
C  ----------- INQUIRE DU NOMBRE MAXIMUM DE SEGMENTS GERES -----------
C
      I1=0
      RETURN
C
   34 CONTINUE
C  ----------- RENVOIE LE NUMERO DE LA COULEUR COURANTE --------------
C
      I1=COLOR
      RETURN
 
35    continue
c     hardcopy ( i1 =choix  1 | 2 )
      print*,'PAS DE HARD-COPY POUR PERIFQ!'
      return

36    continue
c     commentaire dans string(1:i1)
      return
      END
