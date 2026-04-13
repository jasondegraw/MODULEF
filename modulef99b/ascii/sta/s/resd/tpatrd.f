      SUBROUTINE TPATRD (N,MBCL5,NOEUD,NDLE,VAL,NTDL,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                            SP  TPATRD
C                            -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT:   CALCUL DE A= TP*A*P SUR ELLE-MEME
C  ----  A MATRICE  SYMETRIQUE
C
C  PARAMETRES D'ENTREE :
C  ---------------------
C  N      :NBRE DE TERMES A LA RELATION LINEAIRE (R.L)
C  MBCL5  :TABLEAU CONTENANT N,(NO NOEUD,NO D.L,I=1,N) DE LA R.L
C  NOEUD  :N0 DES NOEUDS DES D.L DE LA R.L
C  NDLE   :NO GLOBAL DES D.L DE LA R.L
C  VAL    :VALEUR DES COEFFICIENTS DE LA R.L
C  NTDL   :ORDRE DE LA MATRICE A
C  A      :MATRICE A EN ENTREE ET A=TP*A*P EN SORTIE
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET-FORGES LAN 189 ET IRIA PARIS NOVEMBRE 1979
C ......................................................................
      DOUBLE PRECISION VAL,A,XMAX1,XMAX3, X, XMAX,XMAX2,ADIMAX
      DIMENSION MBCL5(*),NOEUD(*),NDLE(*),VAL(*),A(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTTTT(29),IMPRE,IFILL(3)
  100 FORMAT(' (4)TYPE 4: A',I6,G16.7)
  101 FORMAT(' (7)TYPE3: X=',G15.7,' JA0MAX=',I6,' IAU1=',I6,' IA=',I6)
  102 FORMAT(' (9)TYPE3:X=',G15.7,2(' A',I6,G16.7),' I1=',I5,' I2=',I5)
  104 FORMAT(' (11)TYPE1:I=',I6,' INDL=',I6,' I1=',I6,' I2=',I6)
  106 FORMAT (' (17)TYPE2:I1=',I6,' JMAMAX=',I6,'XMAX=',G15.7,'A',I6,G16
     +.7)
  107 FORMAT(' (23) TYPE 6,7: JMIMAX=',I6,'ADIMAX=',D15.7,' A',I6,G16.7)
C
C     LE PLUS GRAND COEFFICIENT DE LA R.L EST PLACE EN 1-ERE POSITION
C
      CALL CMAXRD(MBCL5,NOEUD,NDLE,VAL)
C
C     INITIALISATIONS DES VARIABLES DU D.L ASSOCIE AU PLUS GRAND COEFFIC
C
      NDLMAX= NDLE(1)
      JA0MAX=(NDLMAX-1)*NDLMAX/2
      JA1MAX= JA0MAX+NDLMAX
      JHMAX= NDLMAX-1
      JMIMAX= 1
      JMAMAX=NTDL
      XMAX=VAL(1)
      XMAX1=1.D0/XMAX
      XMAX2=XMAX*XMAX
      XMAX3=1.D0/XMAX2
      ADIMAX=A(JA1MAX)
C
C     TRAITEMENT DES COLONNES DES D.L DE LA R.L EXCEPTEE LA 1-ERE
C
              DO 3 J=2,N
              JNDL=NDLE(J)
              JA0= (JNDL-1)*JNDL/2
C              JA1=JA0+JNDL    OPTIM
C              JH=JNDL-1     OPTIM
C              JMI=1     OPTIM
C             TYPE 4 PARTIEL (CF TYPE 1 ET 3)
                   DO 4 I=2,N
                   INDL=NDLE(I)
                   IF(INDL.GT.JNDL) GOTO 4
                   IA=JA0+INDL
                   A(IA)=A(IA)+ADIMAX * VAL(I)*VAL(J)*XMAX3
    4              CONTINUE
              IF(IMPRE.LT.0) WRITE (IMPRIM,100) IA, A(IA)
C
C             TRAITEMENT DU TYPE 3 EN 2 ETAPES
C             LA 1-ERE DE 1 A MIN(JNDL,NDLMAX).PAS DE SYMETRIE.
C
              X=-VAL(J)/XMAX
              IAU=MIN(JNDL,NDLMAX)
C             HAUTEUR A TRAITER SANS SYMETRIE
              IAU1=IAU
C             PROTECTION DU TYPE 5
              IF (IAU.EQ.NDLMAX) IAU1= IAU1-1
              IF(IAU1) 3,5,6
    6          IA=JA0
                   DO 7 I= 1,IAU1
                   A(IA+I)=A(IA+I)+X * A(JA0MAX+I)
    7              CONTINUE
              IF(IMPRE.LT.0) WRITE (IMPRIM,101) X,JA0MAX,IAU1,IA
C
C             SAUT DES COEFFICIENTS DE TYPE 5
C
    5         CONTINUE
C              IF(IAU.EQ. NDLMAX) IAU1= IAU1+1    OPTIM
C
C             TRAITEMENT DU TYPE 3 DE NDLMAX+1 A JNDL
C
              I1= NDLMAX+1
               I2=JNDL
              IF(I1.GT.I2) GOTO 3
                   DO 9 I= I1,I2
                   IAM=(I-1)*I/2+NDLMAX
                   IA=JA0+I
                   A(IA)=A(IA)+X * A (IAM)
    9              CONTINUE
              IF(IMPRE.LT.0) WRITE (IMPRIM,102) X,IAM,A(IAM),IA,A(IA),
     +   I1,I2
    3         CONTINUE
C
C     TRAITEMENT DES LIGNES DES D.L DE LA R.L EXCEPTEE LA PREMIERE
C
C     TYPE 1
C
              DO 10 I=2,N
              X=-VAL(I)/XMAX
              INDL=NDLE(I)
               I1=INDL
              I2=NTDL
                   DO 11 J=I1,I2
C                  PROTECTION DU TYPE 7
                   IF(J-NDLMAX) 12,11,13
   12              IAM= JA0MAX +J
                   GOTO 14
   13               IAM=(J-1)*J/2+NDLMAX
   14              IA=(J-1)*J/2+INDL
   15              A(IA)=A(IA) + X*A(IAM)
   11              CONTINUE
              IF(IMPRE.LT.0) WRITE (IMPRIM,104) I,INDL,I1,I2
   10         CONTINUE
C
C     TRAITEMENT DE LA LIGNE DU PLUS GRAND COEFFICIENT DE LA R.L. (TYPE
C
      ADIMAX= ADIMAX / XMAX2
      A(JA1MAX)=ADIMAX
C
C     TRAITEMENT DU TYPE 2
C
      I1=NDLMAX+1
      IF(I1.GT.JMAMAX) GOTO 16
              DO 17 J=I1,JMAMAX
              IAM=(J-1)*J/2+NDLMAX
              A(IAM)=A(IAM)*XMAX1
   17         CONTINUE
      IF(IMPRE.LT.0) WRITE (IMPRIM,106) I1,JMAMAX,XMAX,IAM,A(IAM)
C
C     TRAITEMENT DU TYPE 5 COMPTE TENU DU TRAITEMENT FAIT DES TYPES 8 ET
C
              DO 18 J=2,N
              JNDL= NDLE (J)
              IF(JNDL.LE.NDLMAX) GOTO 18
              IAM=(JNDL-1)*JNDL+NDLMAX
              A(IAM)=A(IAM)-VAL(J)*ADIMAX
   18         CONTINUE
C
C     TRAITEMENT DE LA COLONNE DU PLUS GRAND COEF DE LA R.L TYPES 6,7.
C
   16 IF(JHMAX.EQ.0) GOTO 21
      I2=NDLMAX-1
      IAM=JA0MAX
              DO 22 I=JMIMAX,I2
              IAM=IAM+1
              A(IAM)= A(IAM)*XMAX1
   22         CONTINUE
C
C     TYPE  7
C
              DO 23 I=2,N
              INDL=NDLE(I)
              IF(INDL.GE.NDLMAX) GOTO 23
              IAM=JA0MAX+INDL
              A(IAM)= A(IAM)-VAL(I)*ADIMAX
   23         CONTINUE
      IF(IMPRE.LT.0) WRITE (IMPRIM,107) JMIMAX,ADIMAX,IAM,A(IAM)
C
   21 RETURN
      END
