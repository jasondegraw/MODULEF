      SUBROUTINE TRAPBD(MU,A,X,NDSM,NTDL,Y)
C **********************************************************************
C                            TRAPBD
C **********************************************************************
C BUT :  Y=TRANSPOSEE(A)*X  A MATRICE TRIANGULAIRE INFERIEURE
C ---
C MU   : TABLEAU POINTEUR DE LA MATRICE A
C A    : LA MATRICE
C X    : VECTEUR DE DIMENSION NDSM*NTDL
C NDSM : DIMENSION LIGNE DE X
C NTDL : DIEMNSION COLONNE DE X ET DE A
C Y    : VECTEUR DE DIMENSION NDSM*NTDL
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      DOUBLE PRECISION A,X,Y
      DIMENSION MU(*),A(*),X(NDSM,*),Y(NDSM,*)
      DO 1 J=1,NTDL
       DO 2 I=1,NDSM
         Y(I,J)=0.
    2   CONTINUE
    1  CONTINUE
      JA=0
      DO 3 J=1,NTDL
      JMI=MU(J+1)-MU(J)
       IF (JMI.LE.1) GOTO 4
       I=J-JMI
         JMI=JMI-1
          DO 5 JD=1,JMI
           JA=JA+1
           I=I+1
           DO 6 NDS=1,NDSM
           Y(NDS,I)=Y(NDS,I)+A(JA)*X(NDS,J)
    6       CONTINUE
    5    CONTINUE
    4 JA=JA+1
      DO 7 NDS=1,NDSM
       Y(NDS,J)=Y(NDS,J)+A(JA)*X(NDS,J)
    7 CONTINUE
    3 CONTINUE
      END
