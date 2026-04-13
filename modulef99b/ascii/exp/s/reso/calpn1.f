      SUBROUTINE CALPN1(NTDL,NCODSA,MAT4,MAT5,MAC4,MAC5,MAD4)

C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. CALPN1
C                     -----------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INITIALISE LES POINTEURS MAC4 ET MAC5
C ---
C
C PARAMETRES D ENTREE :
C ---------------------
C NTDL      : LE NOMBRE TOTAL D'INCONNUES
C NCODSA    : LE MODE DE STOCKAGE DE LA STRUCTURE AMAT
C MAC4,MAC5 : LES POINTEURS ASSOCIES A LA STRUCTURE AMAT

C MAD4      : TABLEAU AUXILIAIRE

C
C PARAMETRE DE SORTIE :
C --------------------
C MAC4,MAC5 : LES POINTEURS ASSOCIES A LA STRUCTURE AMAT

C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MAT4(NTDL+1),MAT5(*)
      DIMENSION MAC4(NTDL+1),MAC5(*),MAD4(NTDL)
C
C     INITIALISATION
C     --------------
         DO 1 I=1,NTDL+1
            MAC4(I)=MAT4(I)
1        CONTINUE
C
      IF(NCODSA.LT.0) THEN
C
C     STOCKAGE NON SYMETRIQUE
C     -----------------------
         DO 2 I=1,MAT4(NTDL+1)
            MAC5(I)=MAT5(I)
2        CONTINUE
         RETURN
C
      ELSE
C
C     STOCKAGE SYMETRIQUE
C     -------------------
         DO 3 I=1,NTDL
            MAD4(I)=0
3        CONTINUE
         DO 4 I=1,NTDL
            K1=MAT4(I)+1
            K2=MAT4(I+1)-1
            DO 5 K=K1,K2
               J=MAT5(K)
               MAD4(J)=MAD4(J)+1
5        CONTINUE
4        CONTINUE
C        LE POINTEUR MAC4
         LMAD4=0
         DO 6 I=1,NTDL
            LMAD4=LMAD4+MAD4(I)
            MAC4(I+1)=MAC4(I+1)+LMAD4
            MAD4(I)=MAC4(I)
6        CONTINUE
C        LE TABLEAU MAC5
         DO 7 I=1,NTDL
            DO 8 K=MAT4(I)+1,MAT4(I+1)-1
               J=MAT5(K)
               LI=MAD4(I)+1
               MAC5(LI)=J
               MAD4(I)=LI
               LJ=MAD4(J)+1
               MAC5(LJ)=I
               MAD4(J)=LJ
8           CONTINUE
            MAC5(MAC4(I+1))=I
7        CONTINUE
C        RECLASSEMENT DE MAC5
         DO 9 I=1,NTDL
           K1=MAC4(I)+1
           K2=MAC4(I+1)-1
           DO 10 K=K1,K2
              DO 10 L=K,K2
                 IF(MAC5(K)-MAC5(L)) 10,10,11
11               MAC5K=MAC5(K)
                 MAC5(K)=MAC5(L)
                 MAC5(L)=MAC5K
10         CONTINUE
9       CONTINUE
C
      END IF
C
      RETURN
      END
