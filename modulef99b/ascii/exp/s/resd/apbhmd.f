      SUBROUTINE APBHMD(NCODST,ADR,A,X,NDSM,N,NHYP,LPAGE,NFA,Y,NTDL)
C **********************************************************************
C                            APBHMD
C **********************************************************************
C BUT      : Y=A*X    A MATRICE 'HYMA'
C ---
C   VERSION DOUBLE PRECISION
C NCODST : NO DE STOCKAGE DE A
C ADR    : MATRICE DES ADRESSES DE A
C A      : UNE PAGE DE A
C X      : VECTEUR DE DIMENSION NDSM*NTDL
C NDSM   : NBRE DE SECONDS MEMBRES
C N      : TAILLE DE A
C NHYP   : TAILLE DE LA MATRICE DES ADRESSES
C LPAGE  : DIMENSION D UNE PAGE DE A
C NFA    : NO DE FICHIER DE A (>0 ICI)
C Y      : VECTEUR DE DIMENSION NDSM*NTDL
C NTDL   : NBRE TOTAL DE DEGRES DE LIBERTE
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION S,A,X,Y
      INTEGER ADR(*)
      DIMENSION A(N,N),X(NDSM,*),Y(NDSM,*)
      NT=NTDL-N*(NHYP-1)
        DO 5 J=1,NTDL
         DO 5 I=1,NDSM
         Y(I,J)=0.D0
    5 CONTINUE
      II=0
      IF(NCODST)3,2,1
C
C   A SYMETRIQUE
    1 N2=N
      DO 9 I=1,NHYP
         N1=N
         IF(I.EQ.NHYP) N2=NT
         IJ=II
        DO 4 J=I,NHYP
         IF(J.EQ.NHYP) N1=NT
         MO=ADR(J*(J-1)/2+I)
         IF(MO.EQ.0) GOTO 8
         IPAGE=MO/LPAGE+1
         CALL LECDIR(NFA,IPAGE,A)
           DO 10 K=1,NDSM
           JJ=1
            DO 10 I1=1,N2
           IF(J .EQ. I) JJ=I1
         S=0.D0
             DO 11 J1=JJ,N1
   11        S=S+A(I1,J1)*X(K,J1+IJ)
           Y(K,II+I1)=Y(K,II+I1) + S
   10      CONTINUE
       IF(J .NE. I) GOTO 15
           DO 19 K=1,NDSM
            DO 19 I1=2,N2
             S=0.D0
             JJ=I1-1
              DO 20 J1=1,JJ
   20         S=S+A(J1,I1)*X(K,J1+IJ)
           Y(K,II+I1)=Y(K,II+I1) + S
   19  CONTINUE
        GOTO 8
   15     IK=(I-1)*N
           DO 12 K=1,NDSM
            DO 12 I1=1,N1
         S=0.D0
             DO 13 J1=1,N
   13        S=S+A(J1,I1)*X(K,J1+IK)
           Y(K,IJ+I1)=Y(K,IJ+I1) + S
   12      CONTINUE
    8  IJ=IJ+N
    4 CONTINUE
    9 II=II+N
      RETURN
C
C  A NON N-SYMETRIQUE
    3 N2=N
      DO 16 I=1,NHYP
        IF(I.EQ.NHYP) N2=NT
        N1=N
        IJ=0
       DO 6 J=1,NHYP
         MO=ADR((J-1)*NHYP+I)
         IF(MO.EQ.0) GOTO 18
         IPAGE=MO/LPAGE+1
         CALL LECDIR(NFA,IPAGE,A)
         IF(J.EQ.NHYP) N1=NT
         DO 21 K=1,NDSM
          DO 21 I1=1,N2
           S=0.D0
            DO 22 J1=1,N1
   22       S=S+A(I1,J1)*X(K,IJ+J1)
           Y(K,II+I1)=Y(K,II+I1) + S
   21   CONTINUE
   18 IJ=IJ+N
    6 CONTINUE
   16 II=II+N
      RETURN
C
C   A DIAGONALE
    2 I2=0
      N1=N
      DO 7 I=1,NHYP
       II=II+I
         IPAGE=ADR(II)/LPAGE+1
         CALL LECDIR(NFA,IPAGE,A)
         IF( I.EQ.NHYP) N1=NT
         DO 7 I1=1,N1
         I2=I2+1
         DO 7 J1=1,NDSM
    7     Y(J1,I2)=X(J1,I2)*A(I1,I1)
      END
