      SUBROUTINE TRAHMD(AL1D,AL2D,NHYP,NSMA,LPAGE,NBPAGE,ICODE,ADRA,
     +ADRB,A,B,NFA,NFB,NFAS,ADRS)
C **********************************************************************
C                            TRAHMD
C **********************************************************************
C BUT      : C=AL1D*A+AL2D*B     A MATRICE 'HYMA',B 'HYMA' (SYMETRIQUES)
C ---            LE RESULTAT EST PORTE SUR NFAS
C                VERSION DOUBLE PRECISION
C AL1D : COEFFICIENT REEL DOUBLE PRECISION
C AL2D  : COEFFICIENT REEL DOUBLE PRECISION
C NHYP   : DIMENSION DE LA MATRICE DES ADRESSES
C NSMA  : DIMENSION D UNE PAGE
C LPAGE  : NBRE DE MOTS DES PAGES DE A ET B
C ICODE  : 0 SI B EST DIAGONALE
C          1 SI A ET B ONT MEMES MATRICES D ADRESSES
C          2 CAS GENERAL
C ADRA   : MATRICE DES ADRESSES DE A
C ADRB   : MATRICE DES ADRESSES DE B
C NFA    : NO DE FICHIER DE A (>0 ICI)
C NFB    : NO DE FICHIER DE B (>0 ICI)
C  PROGRAMMEUR  : P. VAN INGELANDT   LILLE 1   919222
C **********************************************************************
      DOUBLE PRECISION A,B
      DOUBLE PRECISION AL1D,AL2D
      INTEGER ADRA(*),ADRB(*),ADRS(*)
      DIMENSION A(*),B(*)
      COMMON/ALHYMA/NEHYMA,IHYMA(12)
      LPAG1=LPAGE/2
C      IPROT=0    OPTIM
      IF (ICODE-1)1,2,3
C
C A ET B ONT MEMES MATRICES D ADRESSES
    2 DO 4 I=1,NBPAGE
         CALL LECDIR (NFA,NEHYMA+I,A)
         CALL LECDIR(NFB,NEHYMA+I,B)
         DO 5 J=1,LPAG1
    5 A(J)=AL1D*A(J)+AL2D*B(J)
      CALL ECRDIR(NFAS,NEHYMA+I,A)
    4 CONTINUE
      RETURN
C B EST DIAGONALE
    1 CONTINUE
      II=0
       DO 8 I=1,NHYP
        IF(I .EQ. 1) GOTO 11
        I1=I-1
        DO 12 J=1,I1
         MO=ADRA(II+J)
          IF(MO.EQ.0) GOTO 12
          IAPAGE=MO/LPAGE+1
         CALL LECDIR(NFA,IAPAGE,A)
        DO 17 K=1,LPAG1
   17    A(K)=AL1D*A(K)
         CALL ECRDIR(NFAS,IAPAGE,A)
   12  CONTINUE
   11   II=II+I
         IAPAGE=ADRA(II)/LPAGE+1
          IBPAGE=ADRB(II)/LPAGE+1
           CALL LECDIR(NFA,IAPAGE,A)
           CALL LECDIR(NFB,IBPAGE,B)
         DO 18 K=1,LPAG1
   18    A(K)=AL1D*A(K)
            KK=1
             DO 9 K=1,NSMA
       A(KK)=A(KK) + AL2D*B(KK)
    9        KK=KK+NSMA+1
         CALL ECRDIR(NFAS,IAPAGE,A)
    8 CONTINUE
      RETURN
C
C  CAS GENERAL
    3 DO 6 J=1,NHYP
         DO 6 I=1,J
             IJ=(J-1)*J/2+I
              MA=ADRA(IJ)
              MB=ADRB(IJ)
              ISP=ADRS(IJ)/LPAGE+1
         IF(MA.EQ.0) GOTO 19
       IAPAGE=MA/LPAGE+1
         CALL LECDIR(NFA,IAPAGE,A)
   19        IF(MB) 14,23,14
   14  IBPAGE=MB/LPAGE+1
      CALL LECDIR(NFB,IBPAGE,B)
           IF(MA) 20,21,20
   20    DO 7 K=1,LPAG1
    7 A(K)=AL1D*A(K)+AL2D*B(K)
         GOTO 13
   21        DO 22 K=1,LPAG1
   22        A(K)=AL2D*B(K)
              GOTO 13
   23        IF(MA) 6,6,15
   15 DO 16 K=1,LPAG1
   16 A(K)=AL1D*A(K)
   13   CALL ECRDIR(NFAS,ISP,A)
    6 CONTINUE
      END
