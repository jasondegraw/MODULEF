      SUBROUTINE AHMNSD(AL1D,AL2D,NHYP,NSMA,LPAGE,ICODE,ADRA,ADRB,ADRS,
     +A,B,NFA,NFB,NFS)
C **********************************************************************
C                            AHMNSD
C **********************************************************************
C BUT :  FORMER LA MATRICE AL1D*A + AL2D*B
C       VERSION DOUBLE PRECISION
C       A ET B SONT STOCKEES SOUS FORME 'HYMA'
C       A ET B SONT  NON SYMETRIQUES
C  PROGRAMMEUR  : P. VAN INGELANDT   LILLE 1   919222
      DOUBLE PRECISION A,B
      DOUBLE PRECISION AL1D,AL2D
      INTEGER ADRA(NHYP,*),ADRB(NHYP,*),ADRS(NHYP,*)
      DIMENSION A(*),B(*)
      LPAG1=LPAGE/2
      DO 1 I=1,NHYP
      IF(I.EQ.1) GOTO 2
C INC = 0  => TRAITEMENT DE LA LIGNE I (COLONNES  1  A  I-1)
C INC=1  => TRAITEMENT DE LA COLONNE I (PAGES 1 A I-1)
      INC=0
      II=I-1
   33 CONTINUE
      DO 3 J=1,II
       IF(INC) 30,30,31
   30   MA=ADRA(I,J)
        MB=ADRB(I,J)
           MS=ADRS(I,J)
           GOTO 32
   31     MA=ADRA(J,I)
           MB=ADRB(J,I)
           MS=ADRS(J,I)
   32    IF(MA.EQ.0.AND. MB.EQ.0) GOTO 3
         IF(MA.EQ.0) GOTO 4
          IAP=MA/LPAGE+1
           CALL LECDIR(NFA,IAP,A)
          IF(MB.EQ. 0) GOTO 5
    4      IBP=MB/LPAGE + 1
            CALL LECDIR(NFB,IBP,B)
              IF(MA.EQ.0) GOTO 7
             DO 6 K=1,LPAG1
    6         A(K)=AL1D*A(K) + AL2D*B(K)
           GOTO 10
    5     DO 8 K=1,LPAG1
    8        A(K)=AL1D*A(K)
          GOTO 10
    7        DO 9 K=1,LPAG1
    9         A(K)=AL2D*B(K)
   10      ISP=MS/LPAGE + 1
         CALL ECRDIR(NFS,ISP,A)
    3   CONTINUE
       INC=INC + 1
       IF(INC .EQ.1) GOTO 33
C
C PAGE DIAGONALE
    2   MA=ADRA(I,I)
        MB=ADRB(I,I)
        MS=ADRS(I,I)
         IAP=MA/LPAGE + 1
         IBP=MB/LPAGE + 1
         ISP=MS/LPAGE + 1
          CALL LECDIR(NFA,IAP,A)
          CALL LECDIR(NFB,IBP,B)
        DO 11  K=1,LPAG1
   11     A(K)=AL1D*A(K) + AL2D*B(K)
      CALL ECRDIR(NFS,ISP,A)
    1 CONTINUE
      END
