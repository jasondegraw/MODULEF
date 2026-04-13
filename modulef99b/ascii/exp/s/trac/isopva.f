      SUBROUTINE ISOPVA(XX,YY,NOP2,NOP5,COOR4,SOLU,
     +                  VALEUR,NEQUI,IER,IPRES,ICHOIX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER LA VALEUR D'UNE ISOVALEUR POINTEE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN : XX,YY,NOP2,NOP5,COOR4,SOLU
C  --   SOLU  : SOLUTION GLOBALE
C       XX,YY : POSITION CHERCHEE
C       COOR4 (NOP4),NOP2,NOP5 : NOTATIONS CANONIQUES
C       IPRES : 1 ISOVALEUR : PRESSION
C       IPRES : 2 PIEZOMETRIE : HAUTEUR
C       ICHOIX : CHOIX DE L'ECRITURE
C              = '7' --> UNIQUEMENT DANS LA FENETRE TEXTE
C              = 'S' --> STANDARD ( COULEUR NON FOND SUR LE DESSIN )
C              = 'F' --> COULEUR FOND SUR LE DESSIN
C              = 'X' --> COULEUR INDETERMINEE SUR LE DESSIN !
C              = 'W' --> NUMERO DE L'ISO !
C  OUT : IER
C  ---
C       IER   : 0 OK , 1 ERREUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B . MULLER PL. GEORGE   INRIA 1987
C  ...................................................................
      DIMENSION NOP2(*),NOP5(*),SOLU(*),VALEUR(NEQUI)
      INTEGER NONO(20),NOPOI(20),FLENBR,COULRF
      CHARACTER TEXTE*40,ICHOIX*1,TNUISO*8  
      CHARACTER*4 NOM1,NOM2
      REAL COOR4(*),COORP(2,30),ALPHA(3),SOL(100),MAT(3,3)
      REAL XXX(60),YYY(60)
C     COMMONS POUR LE TRACE
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ MANFLE / COOFLE(6,100),FLENBR

      EXTERNAL DICHO
      INTEGER DICHO


  100 FORMAT('  VALEUR ',A20,' AU POINT DE COORDONNES ',E13.3,E13.3)
  110 FORMAT('  VALUE ',A20,' ON POINT ',E13.3,E13.3)
C
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      NDIM   = NOP2(1)
      NCOPNP = NOP2(4)
      NE     = NOP2(5)
      NP     = NOP2(22)
C
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      CALL TRFENE(X1,X2,Y1,Y2,IFEN)
      CALL FENTR2(X1,X2,Y1,Y2)
      CALL FENTRI(X1,X2,Y1,Y2)
      NUMERO = 0
      CALL TRMASQ(X1,X2,Y1,Y2,NUMERO)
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
        CALL CLNO5C (NDIM,NCOPNP,NOP5,IA,NCGE,NDSDE,NNO,NONO,NPO,NOPOI
     +                  ,COOR4,COORP)
         DO 2 K=1,NPO
            IF ( NOPOI(K) .EQ. IPOIN ) GO TO 4
    2    CONTINUE
         GO TO 5
    4    CONTINUE
         CALL POSINT(XX,YY,2,NCGE,COORP,ITEST)
         IF ( ITEST .EQ. 1 ) GO TO 6
    5 CONTINUE
      IF ( ITEST .EQ. 0 ) THEN
         WRITE (IMPRIM,*) ' ERREUR ISOPVA : POINT EXTERIEUR '
         RETURN
      END IF
    6 CONTINUE
C     ---   L'ELEMENT I CONTIENT LE POINT IPOIN  :
      IF ( NPO .EQ. 3 .AND. NNO .EQ. 3 ) THEN
         NOM1 = 'TRIA'
         NOM2 = '2P1D' 
      ELSE
         NOM1 = 'BIDO'
         NOM2 = 'N   '
      END IF
      CALL RANGPQ(NOM1,NOM2,NCGE,NNO,NONO,NPO,NOPOI,COORP,
     +            SOLU,XXX,YYY,SOL,NP1)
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
    9 CONTINUE
   12 CONTINUE
C     ---  IELEM EST SELECTIONNE :
      IELEM = NB
      SOL(1) = SOL( ( IELEM - 1 ) * 3 + 1 )
      SOL(2) = SOL( ( IELEM - 1 ) * 3 + 2 )
      SOL(3) = SOL( ( IELEM - 1 ) * 3 + 3 )
      IF (IPRES .EQ. 2 .OR. IPRES .EQ. 4) THEN
        SOL(1) = SOL(1) + YYY( (IELEM -1)*3 + 1)
        SOL(2) = SOL(2) +  YYY( (IELEM -1)*3 + 2)
        SOL(3) = SOL(3) +  YYY( (IELEM -1)*3 + 3)
      ENDIF
C     ---   POSITION DE XX,YY PAR RAPPORT A XXX :
      MAT(1,1) = XXX( ( IELEM - 1 ) * 3 + 1 )
      MAT(1,2) = XXX( ( IELEM - 1 ) * 3 + 2 )
      MAT(1,3) = XXX( ( IELEM - 1 ) * 3 + 3 )
      MAT(2,1) = YYY( ( IELEM - 1 ) * 3 + 1 )
      MAT(2,2) = YYY( ( IELEM - 1 ) * 3 + 2 )
      MAT(2,3) = YYY( ( IELEM - 1 ) * 3 + 3 )
      MAT(3,1) = 1.
      MAT(3,2) = 1.
      MAT(3,3) = 1.
      SOL(4) = XX
      SOL(5) = YY
      SOL(6) = 1.
      EPS = .00001
      CALL SOLS20(MAT,3,SOL(4),ALPHA,IER,EPS)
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
C     MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE ET ADAPTEE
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
C       ON MET LE NUMERO DE L'ISO 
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
      END
