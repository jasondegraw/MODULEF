      SUBROUTINE INPRED(NTDL,SIGMA,MAT4,MAT5,A,LA,MAC4,MAC5,CA,LCA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. INPRED
C                     -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INITIALISATION DE LA MATRICE DE PRECONDITIONNEMENT
C -----
C       VERSION REELLE SIMPLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NTDL      : ORDRE DE LA MATRICE DMAT6E ET DMAT6S
C MAT4,MAT5 : POINTEURS ASSOCIES A LA S.D.E. AMAT
C A         : MATRICE INITIALE NON FACTORISEE
C MAC4,MAC5 : POINTEURS ASSOCIES A LA S.D.S. AMAT
C
C PARAMETRE RESULTAT :
C ------------------
C CA        : MATRICE FACTORISEE
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C ......................................................................
      DOUBLE PRECISION A,CA,ZERO(1)
      DIMENSION MAT4(NTDL+1),MAT5(LA),A(LA)
      DIMENSION MAC4(NTDL+1),MAC5(LCA),CA(LCA)
C
C     INITIALISATION
C     --------------
C
      ZERO(1) = 0.
      CALL DCOPY(LCA,ZERO,0,CA,1)
      DO 100 I = 1,NTDL
      IC0 = MAC4(I)
      DO 100 KT=MAT4(I)+1,MAT4(I+1)-1
         DO 101 KC=IC0+1,MAC4(I+1)-1
            IF (MAT5(KT) .EQ. MAC5(KC)) THEN
               CA(KC) = A(KT)
               IC0    = KC
               GO TO 100
            END IF
 101     CONTINUE
 100  CONTINUE
CDIR$ IVDEP
      DO 102 I = 2,NTDL+1
        CA(MAC4(I)) = A(MAT4(I))*SIGMA
 102  CONTINUE
      END
