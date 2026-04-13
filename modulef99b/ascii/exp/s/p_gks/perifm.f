      SUBROUTINE PERIFM(INSTRU,V1,V2,V3,I1,I2,I3,ICH,STRING)
      INTEGER INSTRU,I1,I2,I3
      REAL V1(*),V2(*),V3(*)
      INTEGER ICH(  *)
      CHARACTER*(*) STRING
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3GE+
C  BUT : DEFINIR LES ACTIONS POUR UNE METAFILE  (EN SORTIE)
C  ---   PLOT 10-GKS V3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : G. LE MEUR , F. TOUZE ,LAL 1987
C*********************************************************************
      SAVE
C     TABLE DE COULEUR
      INTEGER NBCOLO,COLOR
      CHARACTER*4 CHAR4,extend
      CHARACTER*80 FICNOP
      REAL DELTAX,DELTAY,TAILLE
C
      COMMON/COMTRU/ITERM,IPAR(10),III1,III2,METAF
      REAL XX(2),YY(2),THICK
      REAL PXA(100),PYA(100)
C
      INTEGER III1,ITERM,III2,KWTYP,IBID,LX,LY,IFIC,IDIM,NPCI,IPAR,NCOL
      INTEGER ISTA,IERR,KERR,INDICE,ITYP,LENGTH,I,ICOLOR,J,K,N
      INTEGER IOSTAT,IMESUR,IGKTYP,KUNITS,IER,IOP,IOS,ICOLA,METAF,ITAIL
      INTEGER IINFO
      EXTERNAL IINFO
      REAL CB,CG,CR,RX,RY,CHSP,RXCM,RYCM,XX1,XX2,RAPPOR
      character*256 namfil
      DATA ITAIL/1/,ITYP/0/
C
 1250 FORMAT('  -- ',A)
C
C     ----------------------------------------------------------------
C     ------------          AIGUILLAGE GENERAL            ------------
C     ----------------------------------------------------------------
      GOTO(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     &     23,24,25,26,27,28,29,30,31,32,33,34,35,36),INSTRU
c                                {interrogation du device}
      if(instru.lt.0)then
c                                       { impression dans i1= numero d'o
        if(    instru.eq.-1)then
          call wchari(i1,'METAFILE PLOT10 GKS V3')
          return
c                                       { definition des parametre d'app
        elseif(instru.eq.-2)then
          string(1:7)='scratch'
          ich(1)=7
          call rchars('nom de la metafile pour PLOT10 GKS V3'
     +     ,string,ich(1))
          return
c                                       { parametres par defauts ( sans
        elseif(instru.eq.-3)then
          string(1:7)='scratch'
          ich(1)=7
          return
        endif
      endif
      call wchars(' %% ERREUR PERIFM : METAFILE PLOT 10 GKS V3 :'
     +  //' INCONNUE ')
      RETURN
    1 CONTINUE
C        ---   INITIALISATION   --------------------------------------
      DELTAX = 0
      DELTAY = 0
c     nombre de caracteres du nom de la meta file dans ich(1)
      length=ich(1)
      ficnop(1:length)=string(1:length)
      call wchars('Fichier pour la metafile de GKSGRAL: "'
     +            //  string(1:length)//'"')
      call getunf(metaf,ficnop,' ')
C
C OUVERTURE DE GKS .MODIFIER EN FONCTION DU SITE. ICI: VAXLAL
        CALL GQOPS(IOP)
C
        IF (IOP.EQ.0) THEN
          call wchars('ENTREE DANS GKS')
          namfil='errgksm'
          call getunf(ific,namfil,'.lis')
          CALL GOPKS(IFIC,IBID)
        END IF
C
        KWTYP=401400
        THICK=0.1
        CALL GQWKS(2,IERR,ISTA)
        IF (IERR.NE.0.OR.ISTA.NE.1) THEN
            CALL GOPWK(2,METAF,100000)
            CALL GACWK(2)
            CALL ME81GK(METAF,0.,1.,0.,1.)
            call wchars( 'INITIALISATION DE LA METAFILE ')
        END IF
C
        IMESUR=0
        CALL GQDSP(KWTYP,IER,IMESUR,RX,RY,LX,LY)
        RXCM=100.*RX
        RYCM=100.*RY
        RAPPOR=RYCM/RXCM
        CALL GSWN(1,0.,RXCM,0.,RYCM)
        CALL GSVP(1,0.,1.,0.,RAPPOR)
        CALL GSWKWN(2,0.,1.,0.,RAPPOR)
        CALL GSWKVP(2,0.,RX,0.,RX*RAPPOR)
        CALL GQCF(KWTYP,IERR,NBCOLO,ICOLA,NPCI)
C
      call wchars('INITIALISATION METAFILE TERMINEE')
        CALL GSELNT(1)
      CALL GCLRWK(2,1)
C
        TAILLE=0.4
        CALL CATAGK(5-ITAIL)
        RETURN
C
    2 CONTINUE
C        ---   CARACTERISTIQUES GRAPHIQUES  -------------------------
C        I1 = INTENSITEE
C        I2 = CLIGNOTEMENT
C        I3 = COULEUR
C
      COLOR = I3
      CALL GSPLCI(COLOR)
      CALL GSFAI(COLOR)
        RETURN
C
    3 CONTINUE
C        ---   TYPE TRACE DES LIGNES  -------------------------------
C        I1    = TYPE TRACE
C        V1(1) = EPAISSEUR DU TRAIT EN MILLIMETRES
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
C        ---   TRACE LIGNE   -----------------------------------------
C        V1,V2  EXTREMITEES DE LA LIGNE (REAL)
        IF(ITYP.LT.0)RETURN
        XX(1)=V1(1)
        YY(1)=V1(2)
        XX(2)=V2(1)
        YY(2)=V2(2)
C
      IF(INDICE.EQ.1)THEN
         J=IDIM
         PXA(J)=XX(1)
         PYA(J)=YY(1)
         J=J+1
         IDIM=J
      ENDIF
C
        CALL GSELNT(1)
        CALL GPL(2,XX,YY)
        RETURN
C
    5 CONTINUE
C        ---   TEXTE   ----------------------------------------------
C        I1 = NOMBRE DE CARACTERES
C        V1 = POSITION DU TEXTE
C        STRING = TEXT
C
        IF(ITYP.LT.0.OR.COLOR.EQ.0)RETURN
C
C        ---   CENTRAGE   -------------------------------------------
        XX1=V1(1)
        XX2=V1(2)
        CALL GSELNT(1)
      CALL GTX(XX1,XX2,STRING(1:I1))
        RETURN
C
    6 CONTINUE
C        ---   DEBUT DE DESIGNATION D'UNE ZONE   --------------------
C     I1 = NOM
      RETURN
C
    7 CONTINUE
C        ---   FIN      ---------------------------------------------
      RETURN
C
    8 CONTINUE
C        ---   CARACTERISTIQUE DE TRACE DU TEXTE   ------------------
C        V1(1) = TAILLE DU TEXTE EN CENTIMETRES
C        V2(1) = SENS TRACE DU TEXTE  EN FRACTION DE PI/2.
C
        IF(V1(1).EQ.-1.)RETURN
        TAILLE=V1(1)
      CALL GSCHH(TAILLE)
        CHSP=0.2
        CALL GSCHSP(CHSP)
        RETURN
C
    9 CONTINUE
C        ---   DEBUT DE FACETTE   -----------------------------------
      INDICE = 1
      IDIM = 1
        RETURN
C
   10 CONTINUE
C        ---   FIN DE FACETTE    -------------------------------------
      CALL GSELNT(1)
      CALL GSFAIS(1)
      N = IDIM-1
      CALL GFA(N,PXA,PYA)
      INDICE = 0
        RETURN
C
   11 CONTINUE
C        ---   CLEAN DE L'ECRAN   -----------------------------------
      CALL GCLRWK(2,1)
        CALL CATAGK(5-ITAIL)
        RETURN
C
   12 CONTINUE
C        ---   DISPLAY DU SEGMENT   ---------------------------------
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
        RETURN
C
   13 CONTINUE
C        ---   OPEN DU SEGMENT   ------------------------------------
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
        RETURN
C
   14 CONTINUE
C        ---  CLOSE   -----------------------------------------------
        RETURN
C
   15 CONTINUE
C        ---   KILL DU SEGMENT   ------------------------------------
C       ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
        RETURN
C
   16 CONTINUE
C        ---   REMOVE DU SEGMENT   ----------------------------------
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
        RETURN
C
   17 CONTINUE
C        ---   RENVOIE LES VALEURS DU ONTO DANS V1   ----------------
C       AVEC ONTO  =  TAILLE DE L'ECRAN EN CM. (XMIN,XMAX,YMIN,YMAX)
C
      CALL GQDSP(KWTYP,KERR,KUNITS,RX,RY,LX,LY)
        V1(1) = 0.
        V1(2) = 100.*RX
        V1(3) = 0.
        V1(4) = 100.*RY
        RETURN
C
   18 CONTINUE
C        ---   TESTE SI LE SEGMENT EXISTE   -------------------------
C        ICH = NOM DU SEGMENT ICH(1),ICH(2),ICH(3)
C        RENVOIE DANS I2 :  0 SI NOM EXISTE
C                          #0 SI NOM N'EXISTE PAS
        RETURN
C
   19 CONTINUE
C        ---   RENVOIE LE NOM DU SEGMENT SUIVANT   ------------------
C        EN ENTREE :
C        I1 = 1 INITIALISATION DE LA RECHERCHE DES NOMS
C        I1 = 0 NOM SUIVANT
C        EN SORTIE :
C        I2 = 0 SI LA CLE SUIVANTE  XISTE
C        I2 = 1 S'IL N|Y A PLUS DE CLE
C        ICH(1)..(3)  = NOM DE LA CLE
        RETURN
C
   20 CONTINUE
C        ---   UPDATE DES MODIFICATIONS   ---------------------------
        RETURN
C
   21 CONTINUE
C        ---   FERMETURE DU DEVICE   --------------------------------
      CALL GDAWK(2)
      CALL GCLWK(2)
        CLOSE (METAF)
        call wchars('FERMETURE METAFILE')
        RETURN
C
   22 CONTINUE
C        ---   STEREO  I1 = 1 (OUI) I1 = 0 (NON)   ------------------
        RETURN
C
   23 CONTINUE
C        ---   INQCOL: RENVOIE DANS V1(1),V2(1),V3(1) [0...1] LE
C        R,V,B COURANT
C
      CALL GQCR(2,COLOR,1,IER,V1(1),V2(1),V3(1))
C
        RETURN
C
   24 CONTINUE
C        ---   SETCOL: FORCE V1(1),V2(1),V3(1) [0...1] COMME
C        COULEUR COURANTE
C
      I = 1
100      IF(I.LE.2) THEN
         CALL GQECI(2,I,IER,NCOL,J)
         CALL GQCR(2,J,1,IERR,CR,CG,CB)
         IF(CR.EQ.V1(1).AND.CG.EQ.V2(1).AND.CB.EQ.V3(1)) THEN
            COLOR = J
         ELSE
            I = I+1
            GO TO 100
         ENDIF
      ENDIF
        RETURN
C
   25 CONTINUE
C        ---   INBCOL: RENVOIE DANS I1 LE NOMBRE DE COULEURS POSSIBLES
        I1 = NBCOLO
        RETURN
C
   26 CONTINUE
C     SETTBC: FORCE V1(1:),V2(1:),V3(1:) [0...1]
C            DANS LA TABLE DE COULEUR
C                   ENTRE LES INDICES I1 ET I2 INCLUS
C             RENVOIE I3=0 SI TABLE MODIFIABLE SINON I3=-1
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
      I3=0
      K=0
      DO 200 ICOLOR=I1,I2
         K=K+1
         CALL GSCR(2,ICOLOR,V1(K),V2(K),V3(K))
200      CONTINUE
        RETURN
C
   27 CONTINUE
C     INQTBC: RENVOIE DANS V1(1:),V2(1:),V3(1:) [0...1]
C             LA TABLE DE COULEUR COURANTE ENTRE LES INDICES
C             I1 ET I2 INCLUS
C             LES INDICES I1 ET I2 VARIENT ENTRE 0 ET NBCOLO-1
       K=0
      DO 300 ICOLOR=I1,I2
         K=K+1
         CALL GQCR(2,ICOLOR,1,IERR,V1(K),V2(K),V3(K))
300      CONTINUE
        RETURN
C
   28 CONTINUE
C        ---  CLIP HARD  --------------------------------------------
C        V1(1:4)
        RETURN
C
   29 CONTINUE
C        ---   INQFAC: I1 = 0 SI EFFACEMENT SELECTIF   --------------
        I1 = 1
        RETURN
C
   30 CONTINUE
C        ---   INQCUR: I1 = 0 SI EXISTE DES ENTREES   ---------------
        I1 = 1
        RETURN
C
   31 CONTINUE
C        ---   INQMQT: I1 = 0 SI QUALITE MAX DU TEXT EST HARD_WARE
C                      I1 = 1 SI QUALITE MAX DU TEXT EST SOFT_WARE
        I1 = 1
        RETURN
C
   32 CONTINUE
C     ----  CTRTXT CENTRAGE DES TXTC V1(1) => DELTAX,  V(2)=DELTAY
        DELTAX = V1(1)
        DELTAY = V1(2)
33    CONTINUE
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
34    CONTINUE
C     INQNCO : RENVOIE DANS I1 LE NUMERO DE LA COULEUR COURANTE
      I1=COLOR
      RETURN
 
35    continue
c     hardcopy ( i1 =choix  1 | 2 )
      print*,'PAS DE HARD-COPY POUR PERIFM!'
      return

36    continue
c     commentaire dans string(1:i1)
      return
      END
