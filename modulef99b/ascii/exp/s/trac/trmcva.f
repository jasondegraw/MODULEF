      SUBROUTINE TRMCVA(XX,YY,NUMSD,MAI2,MAI3,COOR4,MAIB,MAIC,MAIL,
     +                  SOLU,SOLV,VALEUR,IER,ICHOIX,NPROB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER LA VALEUR D'UNE ISOVALEUR POINTEE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN : XX,YY,NUMSD,MAI2,MAI3,COOR4,MAIL,SOLU
C  --   SOLU  : SOLUTION GLOBALE
C       XX,YY : POSITION CHERCHEE
C       NUMSD : NUMERO DE LA SD TRAITEE ( DE 1 A 10 )
C       MAI2,MAI3,COOR4,MAIC,MAIL : NOTATIONS CANONIQUES
C     ICHOIX : CHOIX DE L'ECRITURE
C              = '7' --> UNIQUEMENT DANS LA FENETRE TEXTE
C              = 'S' --> STANDARD ( COULEUR NON FOND SUR LE DESSIN )
C              = 'F' --> COULEUR FOND SUR LE DESSIN
C              = 'X' --> COULEUR INDETERMINEE SUR LE DESSIN !
C              = 'W' --> NUMERO DE L'ISO !
C     NPROB  : TYPE DE PROBLEME  : 1 --> ISOVALEUR
C                                : 2 --> VITESSE
C  OUT : IER
C  ---
C       IER   : 0 OK , 1 ERREUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE   INRIA 1987
C  ...................................................................
      DIMENSION MAI2(*),MAI3(*),MAIB(*),MAIC(*),MAIL(*),SOLU(*),
     +          VALEUR(*),SOLV(2,*),VECT(2)
      INTEGER PILE,NONO(20),NOPO(20),NREF(26),FLENBR,COULRF,CFAC,CCONT
     +        ,CCONT1,CFAC1
      CHARACTER TEXTE*40,ICHOIX*1,TNUISO*8
      DIMENSION POSIT(3),DIRECR(3)
      REAL COOR4(*),COORP(2,30),ALPHA(3),SOL(100),MAT(3,3),MAT1(3,3)
      REAL XXX(60),YYY(60) 
      CHARACTER*4 CHAR4,NOM1,NOM2
C     COMMONS POUR LE TRACE
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ MANFLE / COOFLE(6,100),FLENBR
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,CMFLEC,VMIN,VMAX

      EXTERNAL DICHO
      INTEGER DICHO
C
  100 FORMAT('  VALEUR ',A20,' AU POINT DE COORDONNES ',E13.3,E13.3)
  110 FORMAT('  VALUE ',A20,' ON POINT ',E13.3,E13.3)
  210 FORMAT(' DEGRE DE LIBERTE NON EXISTANT')
  220 FORMAT(' DEGRE OF FREEDOM DOESN''T EXIST')
  400 FORMAT(' VECTEUR DE COMPOSANTES ',2G12.4,' DE NORME ',G10.4,/,
     + ' AU POINT ',2G12.4)
  410 FORMAT(' VECTOR ',2G12.4,' NORME ',G12.4,/,
     +         ' ON POINT ',2G12.4)
      IMPRIM = IINFO('I')
      NSUP = IINFO('GRAND')
      ILANG  = IINFO('LANGUE')
      NDIM   = MAI2(1)
      NE     = MAI3(1)
      NP     = MAI3(3)
C
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      X1 = XMIF(IFEN)
      X2 = XMAF(IFEN)
      Y1 = YMIF(IFEN)
      Y2 = YMAF(IFEN)
      CALL FENTR2(X1,X2,Y1,Y2)
      CALL FENTRI(X1,X2,Y1,Y2)
      NUMMA = PILE(NUMSD)
      X1 = XMIM(NUMSD,NUMMA)
      X2 = XMAM(NUMSD,NUMMA)
      Y1 = YMIM(NUMSD,NUMMA)
      Y2 = YMAM(NUMSD,NUMMA)
      CALL MASQU2(X1,X2,Y1,Y2)
      CALL MASQUI(X1,X2,Y1,Y2)
C     --------------------------------------------------------------
C     ---   CHERCHER LE POINT LE PLUS PROCHE DE XX,YY -> IPOIN   ---
C     --------------------------------------------------------------
      DMIN = RINFO('GRAND')
      DMAX = DMIN
      DO 1 I=1,NP
         X = COOR4( NDIM * I - 1 )
         Y = COOR4( NDIM * I     )
         DTEST = ( X - XX )*( X - XX ) + ( Y - YY )*( Y - YY )
         IF ( DTEST .LE. DMIN ) THEN
            IPOIN = I
            DMIN = DTEST
         END IF
    1 CONTINUE
C     ---   RESULTAT DE CETTE RECHERCHE :
      IER = 0
      IF ( DMIN .EQ. DMAX ) THEN
         IER = 1
C         ---   PAS DE POINT RETROUVE :
         TEXTE = ' PAS DE POINT RETROUVE '
         CALL BIP(1)
         IF ( ILANG.EQ.1 ) TEXTE = ' NO SUCH POINT         '
         WRITE (IMPRIM,*) TEXTE
         RETURN
      END IF
C        ------------------------------------------------------------
C        ---   CHERCHER UN ELEMENT CONTENANT LE POINT IPOIN       ---
C        ---   ET XX YY
C        ------------------------------------------------------------
      IA  = 1
      DO 5 I=1,NE
         CALL CLMAI5(MAI2,MAIC,MAIL,COOR4,IA,NTYE,NDSDE,NNO,NONO,
     +               NPO,NOPO,COORP,NREF,NCGE,1)
         DO 2 K=1,NPO
            IF ( NOPO(K) .EQ. IPOIN ) GO TO 4
    2    CONTINUE
         GO TO 5
    4    CONTINUE
         CALL POSINT(XX,YY,2,NCGE,COORP,ITEST)
         IF ( ITEST .EQ. 1 ) THEN
            GO TO 6
         END IF
    5 CONTINUE
      IF ( ITEST .EQ. 0 ) THEN
         WRITE (IMPRIM,*) ' ERREUR TRMCVA : POINT EXTERIEUR '
         CALL BIP(1)
         RETURN
      END IF
    6 CONTINUE
C     ---   L'ELEMENT I CONTIENT LE POINT IPOIN  :
      IF ( NPROB .EQ. 0 ) THEN
         CONTINUE
      ELSE IF ( NPROB .EQ. 1 ) THEN
         IF ( SOLU(NONO(1)) .GT. NSUP ) GOTO 30
      ELSE
        IF ( SOLV(1,NONO(1)) .GT. NSUP ) GOTO 30
      ENDIF
      IF (NPROB .EQ. 1) THEN 
        NOM1 = CHAR4(MAIB(4*NTYE-2))
        NOM2 = CHAR4(MAIB(4*NTYE-1))
        CALL RANGPQ(NOM1,NOM2,NCGE,NNO,NONO,NPO,NOPO,COORP,SOLU,
     +              XXX,YYY,SOL,NP1)
        IAD = 3
        DO 9 NB=1,NP1
C        ---   RECHERCHE PLUS FINE :
         COORP(1,1) = XXX( ( NB - 1 ) * IAD + 1 )
         COORP(1,2) = XXX( ( NB - 1 ) * IAD + 2 )
         COORP(1,3) = XXX( ( NB - 1 ) * IAD + 3 )
         COORP(2,1) = YYY( ( NB - 1 ) * IAD + 1 )
         COORP(2,2) = YYY( ( NB - 1 ) * IAD + 2 )
         COORP(2,3) = YYY( ( NB - 1 ) * IAD + 3 )
         CALL POSINT(XX,YY,2,3,COORP,ITEST)
         IF ( ITEST .EQ. 1 ) GO TO 12
    9   CONTINUE
   12   CONTINUE
C     ---  IELEM EST SELECTIONNE :
        IELEM1 = NB
        SOL(1) = SOL( ( IELEM1 - 1 ) * 3 + 1 )
        SOL(2) = SOL( ( IELEM1 - 1 ) * 3 + 2 )
        SOL(3) = SOL( ( IELEM1 - 1 ) * 3 + 3 )
C     ---   POSITION DE XX,YY PAR RAPPORT A XXX :
        MAT(1,1) = XXX( ( IELEM1 - 1 ) * 3 + 1 )
        MAT(1,2) = XXX( ( IELEM1 - 1 ) * 3 + 2 )
        MAT(1,3) = XXX( ( IELEM1 - 1 ) * 3 + 3 )
        MAT(2,1) = YYY( ( IELEM1 - 1 ) * 3 + 1 )
        MAT(2,2) = YYY( ( IELEM1 - 1 ) * 3 + 2 )
        MAT(2,3) = YYY( ( IELEM1 - 1 ) * 3 + 3 )
        MAT(3,1) = 1.
        MAT(3,2) = 1.
        MAT(3,3) = 1.
        SOL(4) = XX
        SOL(5) = YY
        SOL(6) = 1.
        EPS = .00001
        CALL SOLS20(MAT,3,SOL(4),ALPHA(1),IER,EPS)
C     ---   VALEUR VOISINE TROUVEE ( DE FAIT LA SOLUTION ) :
        VAL = ALPHA(1) * SOL(1) + ALPHA(2) * SOL(2) + ALPHA(3) * SOL(3)
C     ---   RECHERCHE DE L'ISOVALEURS :
        IF (ICHOIX .EQ. 'W') THEN
          EPS  = .2
        ELSE
          EPS  = .4
        ENDIF
        DIFFA=EPS*(VALEUR(NEQUI)-VALEUR(1))/NEQUI
        IER  = 0
        K=DICHO(VALEUR,NEQUI,VAL)
        K=MAX(K,1)
        IF(K.LT.NEQUI)THEN
          IF(ABS(VAL-VALEUR(K)).GT.ABS(VAL-VALEUR(K+1)))THEN
            K=K+1
          ENDIF
          IF(ABS(VAL-VALEUR(K)).GT.DIFFA)THEN
            IER = 1
          ENDIF
        ENDIF
        WRITE ( TEXTE , '(G10.4)' ) VAL
        IF ( IER .EQ. 0 ) THEN
          PRINT*,'%%%%%%% LA PLUS PROCHE ISOVALEUR NUMERO',K
     +          ,' VAUT',VALEUR(K)
        ENDIF
        LONG=LONGG(TEXTE)
C       MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE ET ADAPTEE
        CALL INQFNT(XMI,XMA,YMI,YMA)
        CALL DRW3TX((YMA-YMI)*0.0125,0.,0)
        IF (ICHOIX .EQ. 'S') THEN
          ICOL = -1
          CALL LIGH3(-1,-1,COULRF(ICOL))
          CALL TXT2D(TEXTE,LONG,XX,YY)
        ELSE IF( ICHOIX .EQ. 'F') THEN
          ICOL = 0
          CALL LIGH3(-1,-1,ICOL)
          CALL TXT2D(TEXTE,LONG,XX,YY)
          CALL LIGH3(-1,-1,COULRF(-1))
        ELSE IF (ICHOIX .EQ. 'X') THEN
          ICOL = 1
          CALL LIGH3(-1,-1,COULRF(ICOL))
          CALL TXT2D(TEXTE,LONG,XX,YY)
          CALL LIGH3(-1,-1,COULRF(-1))
        ELSE IF (ICHOIX .EQ. 'W') THEN
C         ON MET LE NUMERO DE L'ISO 
          ICOL = -1
          IF(IER.EQ.0)THEN
            TNUISO='       '
            CALL LIGH3(-1,-1,COULRF(ICOL))
            WRITE(TNUISO,'(I8)')K
            LL=LONGG(TNUISO)
            CALL CTRTXT(0.5,0.5)
            CALL TXT2D(TNUISO,LL,XX,YY)
            CALL CTRTXT(0.,0.)
          ELSE
            PRINT*,'%%%%%%% TROP LOIN DE L''ISOVALEUR!.',K
          ENDIF
        ENDIF
        IF (ILANG .EQ. 0) THEN
          WRITE(IMPRIM,100) TEXTE(1:LONG) ,XX,YY
        ELSE
          WRITE(IMPRIM,110) TEXTE(1:LONG) ,XX,YY
        ENDIF
C           --- RESTAURATION POUR REIMPRESSION
        IF ( FLENBR .GE. 100 ) THEN
          NUMMAN = 1
        ELSE
          FLENBR = FLENBR + 1
          NUMMAN = FLENBR
        ENDIF
        COOFLE(1,NUMMAN) = XX
        COOFLE(2,NUMMAN) = YY
        COOFLE(3,NUMMAN) = 0
        COOFLE(4,NUMMAN) = FLOAT(LONG)
        IF (ICHOIX .EQ. 'W') THEN
          COOFLE(5,NUMMAN) = K
        ELSE
          COOFLE(5,NUMMAN) = VAL
        ENDIF
        COOFLE(6,NUMMAN) = FLOAT(ICOL)
      ELSE
       CALL CALVEC(COORP,XX,YY,NNO,NONO,NPO,NOPO,NCGE,SOLV,VECT,2)
        DIST = SQRT(VECT(1)**2+VECT(2)**2)
        IF (ICHOIX .EQ. 'X') THEN
         NUMFEN = 0
         NUMASQ = 0
         CALL TRFENE(XFIN,XFAX,YFIN,YFAX,NUMFEN)
         CALL TRMASQ(XMIN,XMAX,YMIN,YMAX,NUMASQ)
         ECHELC = (XMAX-XMIN)*CMFLEC /((XFAX-XFIN)*VALMAX)
         DISTF =  (XMAX-XMIN)*VMIN /(XFAX-XFIN)
C     DEFINITION DES CARACTERISTIQUES DU TRACE
         DIST1 = DIST*ECHELC
         CALL THICK(0.01)
         CALL INBCOL(NBCOL)
         IF (NBCOL.LE.8) THEN
C              PAS LA COULEUR DU FOND POUR LES FACES
           CFAC = COULRF(-1)
           CFAC1 = -1
C              COULEUR DU FOND POUR LES ARETES
           CCONT = 0
           CCONT1 = 0
          ELSE
C              COULEUR FACE
            CFAC = COULRF(10)
C              COULEUR D'ARETE  ...............????
            CCONT = COULRF(15)
            CCONT1 = 15
            CFAC1 = 10
         END IF
          V1 = VECT(1)*ECHELC
          V2 = VECT(2)*ECHELC
          CALL TRAFLE(XX,YY,DIST1,V1,V2,CFAC,CCONT,IFLEC,DISTF)
C           --- RESTAURATION POUR REIMPRESSION
          IF ( FLENBR .GE. 100 ) THEN
            NUMMAN = 1
          ELSE
            FLENBR = FLENBR + 1
            NUMMAN = FLENBR
          ENDIF
          COOFLE(1,NUMMAN) = XX
          COOFLE(2,NUMMAN) = YY
          COOFLE(3,NUMMAN) = V1
          COOFLE(4,NUMMAN) = V2
          COOFLE(5,NUMMAN) = FLOAT(CFAC1)
          COOFLE(6,NUMMAN) = FLOAT(CCONT1)
        ENDIF
        IF (ILANG .EQ. 0) THEN
          WRITE(IMPRIM,400) VECT(1),VECT(2),DIST,XX,YY
        ELSE
          WRITE(IMPRIM,410)  VECT(1),VECT(2),DIST,XX,YY
        ENDIF
      ENDIF
      RETURN
   30 CONTINUE
      IF (ILANG .EQ. 0) THEN
        WRITE(IMPRIM,210)
      ELSE
        WRITE(IMPRIM,220)
      ENDIF
      END 
