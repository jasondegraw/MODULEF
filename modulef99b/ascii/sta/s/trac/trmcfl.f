      SUBROUTINE TRMCFL(M,COOR4,B4,NOE,NE,MAI2,MAIC,MAIK,MAIL,ITRAIT
     +                  ,ADRENO,NUMREF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : TRACE  DES FLUX EN BIDIMENSIONNEL
C   ---
C   PARAMETRES D ENTREE :
C   ---------------------
C   M       : SUPER-TABLEAU DE TRAVAIL
C   CMFLEC  : LONGUEUR EN CM DE LA PLUS GRANDE FLECHE A TRACER
C             OU ' DENSITE ' DES HACHURES SI ICRI >1
C   IFLEC   : EXTREMITE DE LA FLECHE :
C             > 0 : EN FORME DE TRIANGLE
C             < 0 : EN FORME DE FLECHE
C             1 OU -1 : PROPORTIONNELLE A LA FLECHE
C             2 OU -2 : FIXEE
C   TRANEX  : .TRUE. POUR EFFECTUER UN TRACE ANNEXE (S.P. ANEX )
C             .FALSE. SINON
C   COOR4   : COORDONNEES DES POINTS DU MAILLAGE
C   B4      : TABLEAU B4 A VISUALISER
C   NOE     : NOMBRE DE NOEUDS
C   ADRENO  : POINTEUR QUI POINTE SUR LE PREMIER NOEUD
C   NUMREF  : NUMREF(1) = 0 ON VISUALISE LES FLUX PARTOUT
C                   NUMREF(1) <>0 ON VISUALISE LES FLUX SUR LES
C                   NUMREF(1) NUMERO DE REFERENCES STOCKEES DANS
C                   NUMREF(2:NUMREF(1)+1)
C                   NUMREF(1)  < 0 ON VISUALISE TOUTES LES REFERENCES
C
C  NUMREF ALIAS INDIC DANS TRMACW : SET AUSSI POUR LES ISOVALEURS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  B.MULLER    I.N.R.I.A.         1987
C  .....................................................................
      LOGICAL TRANEX
      DIMENSION NOPO(20),NONO(20),COOR(60),NREF(100)
      DIMENSION COOR4(2,*),B4(*),M(*),ADRENO(*),NUMREF(*),MAI2(*),
     +           MAIC(*),MAIL(*)
      EXTERNAL COULRF
      REAL MAIK(*)
      INTEGER COULRF,CFAC,CCONT
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,CMFLEC,VMIN,VMAX
C
      CMFLEC = ABS( CMFLEC )
C
C    RECHERCHE DE BMAX SI IOFLEC = 0
C    -------------------------------
       DIRMAX = MAX(ABS(VALMAX),ABS(VALMIN))
C
C
C     REMISE DE LA DISTANCE DANS LE SYSTEME OBJET
      NUMFEN = 0
      NUMASQ = 0
      CALL TRFENE(XFIN,XFAX,YFIN,YFAX,NUMFEN)
      CALL TRMASQ(XMIN,XMAX,YMIN,YMAX,NUMASQ)
      ECHELC = (XMAX-XMIN)*CMFLEC /((XFAX-XFIN)*DIRMAX)
      DISTF =  (XMAX-XMIN)*VMIN /(XFAX-XFIN)
C     DEFINITION DES CARACTERISTIQUES DU TRACE
      CALL THICK(0.01)
      CALL INBCOL(NBCOL)
      IF (NBCOL.LE.2) THEN
C              PAS LA COULEUR DU FOND POUR LES FACES
          CFAC = COULRF(-1)
C              COULEUR DU FOND POUR LES ARETES
          CCONT = 0
        ELSE
C              COULEUR FACE
          CFAC = COULRF(10)
C              COULEUR D'ARETE  ...............????
          CCONT = COULRF(15)
       END IF
C
C   LE TRACE
C   --------
C      CALL READRE(2,'FLUX',IACNB,NOE,M,NRET)
C      IACNB1 =IACNB - 1
C      DO 20  J  =1 , NOE
C   20   M(IACNB1+J) = -1
      IA = 1
      IFLAG =1
      IF (NUMREF(1) .NE. 0 ) IFLAG =0
      DO 22 J=1,NE
        CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA,NTYE,NDSDE,NNO,NONO,
     +             NPO,NOPO,COOR,NREF,NCGE,IFLAG)
        NARET = NBARET(NCGE)
        NOARET = NNO/NARET
C
C       CALCUL DU SENS DU FLUX
C
        ZZ = 0
        INOEU =1
        DO 23 I = 1 , NPO
          K = I + 1
          IF (NUMREF(1) .NE. 0) THEN
           KKK= NPO + I
           IF (NREF(KKK) .EQ.0) THEN
              INOEU = INOEU+NOARET
              GOTO 23
         ENDIF
         IF (NUMREF(1) .GT.0) THEN
              DO 25  JJ = 1 , NUMREF(1)
                IF (NUMREF(JJ) .EQ. NREF(KKK)) GOTO 26
   25         CONTINUE
              INOEU = INOEU+NOARET
              GOTO 23
   26         CONTINUE
            ENDIF
          ENDIF
          IF (K .GT. NPO) K = 1
C        CALCUL DE LA NORMAL A L'ARETE
             XX = COOR(2*K) - COOR(2*I)
             YY = -(COOR(2*K- 1) - COOR(2*I-1))
             ISENS = ISIGNO(YY,-XX,ZZ)
             RNORME =SQRT(XX**2+YY**2)
             XX = XX/RNORME
             YY = YY/RNORME
C
C           CALCUL DES COORDONNEES DES NOEUDS SUR L'ARETE
            DO 24 II = 1 , NOARET
C              IF (M(IACNB1 + NONO(INOEU)) .NE. -1) THEN
C              POINT DEJA TRAITER
C               INOEU = INOEU + 1
C               GOTO 24
C              ENDIF
              IANOE = ADRENO(2*NTYE-1)
              XREF = MAIK(IANOE + 2*INOEU-1)
              YREF = MAIK(IANOE + 2*INOEU)
              CALL PONOEU(NCGE,NOPO,COOR4,XREF,YREF,XELM,YELM)
              DIST = B4(NONO(INOEU)) * ECHELC * ISENS
C              M(IACNB1 + NONO(INOEU)) = 0
              INOEU = INOEU + 1
              IF (ABS(DIST) .GE. 1E-12) THEN
C       TRACER
                CALL DRAW3(ITRAIT)
                CALL LIGH3(-1,-1,CFAC)
                CALL TRAFLE(XELM,YELM,DIST,XX,YY,CFAC,CCONT,IFLEC,DISTF)
              ENDIF
   24       CONTINUE
   23     CONTINUE
   22 CONTINUE
      CALL TUER('FLUX',M)
      CALL THICK(0.5)
      END
