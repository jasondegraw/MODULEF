      SUBROUTINE ADRHM2(NHYP,NCODST,LPAGE,NTY,ADRA,ADRC,A,B,NFC,NFA)
C **********************************************************************
C                            ADRHM2
C **********************************************************************
C BUT: FORMER LA MATRICE C DE MATRICE DES ADRESSES ADRC A PARTIR
C           DE '    '     A  '     '            '    ADRA
C     C SE TROUVE SUR LE FICHIER EN ACCES DIRECT NFC(>0 ICI)
C     NCODST NO DE CODE DE STOCKAGE DE A (0 OU 1)
C     A      '      '        '               '      NFA
C     NTY : TYPE DE A
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C **********************************************************************
      INTEGER ADRA(*),ADRC(*)
      DIMENSION A(*),B(*)
      LPAG1=LPAGE
      IF(NTY.EQ.5) LPAG1=LPAGE/2
       IF(NCODST) 1,2,1
C
C  A NEST PAS DIAGONALE
    1 IJ=0
      DO 3 J=1,NHYP
        DO 3 I=1,J
          IJ=IJ+1
           MOA=ADRA(IJ)
           MOC=ADRC(IJ)
             L=MOA*MOC
         IF(L) 4,5,4
    4     IAPAGE=MOA/LPAGE + 1
          ICPAGE=MOC/LPAGE + 1
          CALL LECDIR(NFA,IAPAGE,A)
          CALL ECRDIR(NFC,ICPAGE,A)
          GOTO 3
    5    IF(MOC .EQ.0) GOTO 3
          DO 6 K=1,LPAG1
    6         A(K)=0.
              ICPAGE=MOC/LPAGE + 1
          CALL ECRDIR(NFC,ICPAGE,A)
    3 CONTINUE
      RETURN
C
C  A EST DIAGONALE
    2 II=0
      DO 8 K=1,LPAG1
    8  B(K)=0.
       DO 7 I=1,NHYP
       IF(I .EQ. 1) GOTO 11
        I1=I-1
        IJ=II
        DO 10 J=1,I1
        IJ=IJ+1
         MO=ADRC(IJ)
          IF(MO .EQ.0) GOTO 10
        ICPAGE=MO/LPAGE + 1
         CALL ECRDIR(NFC,ICPAGE,B)
   10 CONTINUE
   11     II=II+I
         MOA=ADRA(II)
          IAPAGE=MOA/LPAGE + 1
           ICPAGE=ADRC(II)/LPAGE + 1
          CALL LECDIR(NFA,IAPAGE,A)
          CALL ECRDIR(NFC,ICPAGE,A)
    7 CONTINUE
      END
