      SUBROUTINE COBD11(M,MPL4,NOEFF,NTYN7,NBFR,NOFR,NTATYP,NTY,
     +   VAL,DVAL,CVAL,LB3,LB4,MBDC3,BDC4,DBDC4,CBDC4,COO4,NDIM,
     +   ICONST,FONINT,VALCLR,VALCLD,VALCLC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  COBD11 : CONSTRUIRE LES TABLEAUX BDC3 ET BDC4
C  ------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  -----------
C  MPL4       : TABLEAU DE LA S.D.MPLR
C  NOEFF      : NOMBRE DE NOEUDS REFERENCES
C  NTYN7      : TABLEAU DES TYPES DE NOEUDS
C  NBFR       : NOMBRE DE NUMEROS DE REFERENCE UTILISES
C  NOFR       : TABLEAU NOFR(NBFR,3)
C  NTATYP     : TABLEAU DE DIMENSION (NBFR,NTYNOE+2) OU:
C               NTATYP(I,1):NOMBRE DE TYPES DE NOEUDS QUI
C                           CONTIENNENT L'INCONNUE I
C               NTATYP(I,2):NUMERO DU MNEMONIQUE QUI CORRESPOND
C                           A NOFR(I,3)
C               NTATYP(I,3)-NTATYP(I,NTYNOE+2) LES TYPES DE NOEUDS
C  NTY        : TYPE DES VALEURS A BLOQUER
C  VAL,DVAL,  
C  CVAL       : LE TABLEAU DES VALEURS A BLOQUER
C  LB3,LB4    : LES LONGUEURS DES TABLEAUX BDCL3,BDCL4
C  MBDC3      : LE TABLEAU BDCL3
C  BDC4       : LE TABLEAU BDC4 EN SIMPLE PRECISION
C  DBDC4      : LE TABLEAU BDC4 EN DOUBLE PRECISION
C  CBDC4      : LE TABLEAU BDC4 EN COMPLEX SIMPLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU      INRIA
C  ...................................................................
      INTEGER M(*)
      DOUBLE PRECISION DVAL,DBDC4,VALCLD
      COMPLEX CVAL,CBDC4,VALCLC
      DIMENSION  MPL4(NOEFF,2),NTYN7(*),NOFR(NBFR,*),NTATYP(NBFR,*),
     +           VAL(*),DVAL(*),CVAL(*),MBDC3(*),BDC4(*),DBDC4(*),
     +           CBDC4(*),COO4(NDIM,*)
      LOGICAL FONINT
      EXTERNAL VALCLR,VALCLD,VALCLC
C
      DO 1 I=1,NOEFF
C
C        RECHERCHE SUR LE NUMERO DE REFERENCE
C        ------------------------------------
         NREF   = MPL4(I,2)
         NONOEU = MPL4(I,1)
         DO 2 J=1,NBFR
            IF ( NREF .NE. NOFR(J,1) ) GO TO 2
            NTYNE = NTYN7(NONOEU)
C
C             LE NOEUD A UN NUMERO DE REFERENCE QUI INTERESSE
C             RECHERCHE SUR LE TYPE
C             ---------------------
            NBNOE = NTATYP(J,1)
            DO 3 K=1,NBNOE
               IF ( NTYNE .NE. NTATYP(J,2*K+1) ) GO TO 3
               KK = K
               GO TO 4
    3       CONTINUE
            GO TO 2
    4       CONTINUE
            MBDC3(LB3+1) = 1
            MBDC3(LB3+2) = NONOEU
            MBDC3(LB3+3) = NTATYP(J,2*KK)
            LB3 = LB3 + 3
            IF ( ICONST .NE. 1 ) THEN
               X = COO4(1,NONOEU)
               Y = COO4(2,NONOEU)
               IF ( NDIM .EQ. 3 ) Z = COO4(3,NONOEU)
            END IF
            IF ( NTY .EQ. 2 ) THEN
               IF ( ICONST .EQ. 1 ) THEN
                  BDC4(LB4+1) = VAL(J)
               ELSE
                  IF (FONINT) THEN
                     BDC4(LB4+1) = VALCL1(M,J,X,Y,Z)
                  ELSE
                     BDC4(LB4+1) = VALCLR(J,X,Y,Z)
                  ENDIF
               END IF
            ELSE IF ( NTY .EQ. 5 ) THEN
               IF ( ICONST .EQ. 1 ) THEN
                  DBDC4(LB4+1) = DVAL(J)
               ELSE
                  IF (FONINT) THEN
                     DBDC4(LB4+1) = VALCL1(M,J,X,Y,Z)
                  ELSE
                     DBDC4(LB4+1) = VALCLD(J,X,Y,Z)
                  ENDIF
               END IF
            ELSE IF ( NTY .EQ. 6 ) THEN
               IF ( ICONST .EQ. 1 ) THEN
                  CBDC4(LB4+1) = CVAL(J)
               ELSE
                  IF (FONINT) THEN
                     CBDC4(LB4+1) = VALCL1(M,J,X,Y,Z)
                  ELSE
                     CBDC4(LB4+1) = VALCLC(J,X,Y,Z)
                  ENDIF
               END IF
            END IF
            LB4 = LB4 + 1
    2    CONTINUE
    1 CONTINUE
      IF ((NTY.EQ.5).OR.(NTY.EQ.6)) LB4 = 2*LB4
      END
