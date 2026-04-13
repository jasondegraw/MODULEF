      SUBROUTINE AHSNSD(AL1D,AL2D,NHYP,NSMA,LPAGE,ICODE,ADRA,ADRB,ADRS
     +,A,B,NFA,NFB,NFS)
C **********************************************************************
C                            AHSNSD
C **********************************************************************
C BUT :  FORMER LA MATRICE AL1D*A + AL2D*B
C       VERSION DOUBLE PRECISION
C       A ET B  SONT STOCKEES SOUS FORME 'HYMA'
C       A EST NON SYMETRIQUE    B EST SYMETRIQUE
C  PROGRAMMEUR  : P. VAN INGELANDT   LILLE 1   919222
      DOUBLE PRECISION A,B
      DOUBLE PRECISION AL1D,AL2D
      INTEGER ADRA(NHYP,*),ADRB(*),ADRS(NHYP,*)
      DIMENSION A(*),B(*)
      LPAG1=LPAGE/2
      IJ=0
      DO 1 I=1,NHYP
      IF(I .EQ.1) GOTO 2
C
C TRAITEMENT DES PAGES SOUS-DIAGONALES
       II=I-1
         DO 3 J=1,II
      MA=ADRA(I,J)
          IF (MA .EQ.0) GOTO 3
        IAP=MA/LPAGE + 1
         CALL LECDIR(NFA,IAP,A)
          DO 4 K=1,LPAG1
    4      A(K)=AL1D*A(K)
         ISP=ADRS(I,J)/LPAGE + 1
        CALL ECRDIR(NFS,ISP,A)
    3 CONTINUE
C
C TRAITEMENT DES PAGES AU-DESSUS DE LA DIAGONALE  +  DIAGONALE
    2 DO 5 J=1,I
        MA=ADRA(J,I)
        MB=ADRB(IJ+J)
        IF(MA.EQ.0 .AND. MB.EQ.0) GOTO 5
        IF(MA .EQ.0) GOTO 6
         IAP=MA/LPAGE + 1
          CALL LECDIR(NFA,IAP,A)
           IF(MB.EQ.0) GOTO 7
    6      IBP=MB/LPAGE + 1
             CALL LECDIR(NFB,IBP,B)
              IF(MA.EQ.0) GOTO 8
               DO 9 K=1,LPAG1
    9           A(K)=AL1D*A(K) + AL2D*B(K)
            GOTO 10
    7       DO 11  K=1,LPAG1
   11        A(K)=AL1D*A(K)
             GOTO 10
    8         DO 12 K=1,LPAG1
   12        A(K)=B(K)*AL2D
   10    ISP=ADRS(J,I)/LPAGE + 1
        CALL ECRDIR(NFS,ISP,A)
    5 CONTINUE
    1 IJ=IJ + I
      END
