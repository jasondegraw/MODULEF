      SUBROUTINE TC3Q2X(NF,NTYP,NPE,NPFACE,NPIS,POISMS,X,Y,Z,COND,
     +                  POLQ2,POLQ1,VDPSQ2,VDPSQ1,IAFL3,NREF,FL3)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :
C     ---
C     CALCUL DU TABLEAU FL3 DU FLUX ELEMENTAIRE
C     SUR UNE FACE D UN ELEMENT HEXA3Q2D OU HEXA3Q2C THERMIQUE
C
C     PARAMETRES D ENTREE :
C     -------------------
C     NF           : NUMERO DE LA FACE TRAITEE
C     NTYP         : TYPE DE L ELEMENT ,0=DROIT,1=COURBE
C     NPE          : NOMBRE DE POINTS DE L ELEMENT
C     NPFACE       : NOMBRE DE POINTS D UNE FACE D UN ELEMENT
C     NPIS         : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CARRE DE REFERENCE
C     POISMS       : POIDS DE LA FORMULE D INTEGRATION SUR LE CARRE
C     X,Y,Z        : COORDONNEES DES NOEUDS DE L ELEMENT
C     COND         : TENSEUR DE CONDUCTIVITE DE L ELEMENT
C     POLQ2        : VALEUR DES POLYNOMES DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION SUR LES FACES
C                   DE L HEXAEDRE DE REFERENCE
C     POLQ1        : VALEUR DES POLYNOMES DE BASE DE Q1(R3)
C                   AUX POINTS D INTEGRATION SUR LES FACES
C                   DE L HEXAEDRE DE REFERENCE
C     VDPSQ2       : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q'2(R2
C                   AUX POINTS D INTEGRATION
C     VDPSQ1       : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R2)
C                   AUX POINTS D INTEGRATION
C     IAFL3        : ADRESSE DE FL3 DANS LE FLUX ELEMENTAIRE
C     NREF         : NOMBRE DE FACES REFERENCEES DE L'ELEMENT
C
C     PARAMETRES RESULTATS :
C     --------------------
C     FL3          : FLUX ELEMENTAIRE
C
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  : J.N.RICHET    LAN189   1979
C  ..................................................................
      INTEGER NLOC(8,6)
      DIMENSION X(*),Y(*),Z(*),COND(3,*),POISMS(*),FL3(*),
     +          POLQ2(20,9,*),POLQ1(8,9,*),
     +          A(3,8),VDPSQ2(2,8,*),VDPSQ1(2,4,*)
      COMMON/THELA0/INDICV,INDICS,INDICA,IN4,NN513(513),
     +              DFINS(6,9,6),DELTS(9,6),NN(129)
      DATA NLOC/ 1, 4, 3, 2, 12, 11, 10,  9,
     +           1, 5, 8, 4, 13, 20, 16, 12,
     +           1, 2, 6, 5,  9, 14, 17, 13,
     +           5, 6, 7, 8, 17, 18, 19, 20,
     +           2, 3, 7, 6, 10, 15, 18, 14,
     +           3, 4, 8, 7, 11, 16, 19, 15/
C
      DO 18 L=1,NPIS
         IF (INDICS)1,1,8
    1    DO 2 J=1,3
            DO 2 I=1,2
    2          DFINS(I+(J-1)*2,L,NF) = 0.
         IF(NTYP)3,3,5
    3    DO 4 I=1,2
            DO 4 K=1,NPFACE
               M = NLOC(K,NF)
               DFINS(I,L,NF)   = DFINS(I,L,NF)   + VDPSQ1(I,K,L) * X(M)
               DFINS(I+2,L,NF) = DFINS(I+2,L,NF) + VDPSQ1(I,K,L) * Y(M)
               DFINS(I+4,L,NF) = DFINS(I+4,L,NF) + VDPSQ1(I,K,L) * Z(M)
    4    CONTINUE
         GO TO 7
    5    DO 6 I=1,2
            DO 6 K=1,NPFACE
               M = NLOC(K,NF)
               DFINS(I,L,NF)   = DFINS(I,L,NF)   + VDPSQ2(I,K,L) * X(M)
               DFINS(I+2,L,NF) = DFINS(I+2,L,NF) + VDPSQ2(I,K,L) * Y(M)
               DFINS(I+4,L,NF) = DFINS(I+4,L,NF) + VDPSQ2(I,K,L) * Z(M)
    6    CONTINUE
    7    DELTS(L,NF) = SQRT(
     +     (DFINS(1,L,NF)*DFINS(4,L,NF)-DFINS(3,L,NF)*DFINS(2,L,NF))**2
     +    +(DFINS(3,L,NF)*DFINS(6,L,NF)-DFINS(5,L,NF)*DFINS(4,L,NF))**2
     +    +(DFINS(5,L,NF)*DFINS(2,L,NF)-DFINS(1,L,NF)*DFINS(6,L,NF))**2)
    8    CONTINUE
         XN = DFINS(3,L,NF)*DFINS(6,L,NF) - DFINS(5,L,NF)*DFINS(4,L,NF)
         YN = DFINS(5,L,NF)*DFINS(2,L,NF) - DFINS(1,L,NF)*DFINS(6,L,NF)
         ZN = DFINS(1,L,NF)*DFINS(4,L,NF) - DFINS(3,L,NF)*DFINS(2,L,NF)
         T  = SQRT( XN*XN + YN*YN + ZN*ZN )
         XN = XN / T
         YN = YN / T
         ZN = ZN / T
C         XB = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8) ) / 8.
C         YB = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8) ) / 8.
C         ZB = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8) ) / 8.
C         XF = 0.                OPTIMISEUR
C         YF = 0.
C         ZF = 0.
C         IF(NTYP)9,9,11
C    9    CONTINUE
C         DO 10 N=1,NPE
C            XF = XF + POLQ1(N,L,NF) * X(N)
C            YF = YF + POLQ1(N,L,NF) * Y(N)
C            ZF = ZF + POLQ1(N,L,NF) * Z(N)
C   10    CONTINUE
C         GO TO 13
C   11    CONTINUE
C         DO 12 N=1,NPE
C            XF = XF + POLQ2(N,L,NF) * X(N)
C            YF = YF + POLQ2(N,L,NF) * Y(N)
C            ZF = ZF + POLQ2(N,L,NF) * Z(N)
C   12    CONTINUE
C   13    CONTINUE
C         EPS = XN*(XF-XB) + YN*(YF-YB) + ZN*(ZF-ZB)
C         IF(EPS)14,14,15
C   14    EPS = -1.
C         GO TO 16
C   15    EPS = 1.
C   16    CONTINUE
         CALL AB0R(3,3,8,COND,VDPSQ2(1,1,L),A)
         T = POISMS(L) * DELTS(L,NF)
         DO 17 K=1,8
            NK = IAFL3 + NLOC(K,NF)
            FL3(NK) = FL3(NK)+(A(1,K)*XN+A(2,K)*YN+A(3,K)*ZN)*T
   17    CONTINUE
   18 CONTINUE
      INDICA = INDICA + 1
      IF (INDICA.EQ.NREF) INDICS = 1
      END
