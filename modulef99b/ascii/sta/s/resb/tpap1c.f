      SUBROUTINE TPAP1C (N,MBCL5,NOEUD,NDLE,VAL,NTDL,LBDPDL,MUDL,A)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   CALCUL DE A= TP*A*P SUR ELLE-MEME
C  ---     A MATRICE PROFIL SYMETRIQUE . MUDL POINTEUR PAR D.L
C
C  PARAMETRES D'ENTREE :
C  ---------------------
C  N      :NBRE DE TERMES A LA RELATION LINEAIRE (R.L)
C  MBCL5  :TABLEAU CONTENANT N,(NO NOEUD,NO D.L,I=1,N) DE LA R.L
C  NOEUD  :N0 DES NOEUDS DES D.L DE LA R.L
C  NDLE   :NO GLOBAL DES D.L DE LA R.L
C  VAL    :VALEUR DES COEFFICIENTS DE LA R.L
C  NTDL   :ORDRE DE LA MATRICE A
C  MUDL   :MUDL(1)=0  MUDL(I+1)=ADRESSE DU I-EME COEFFICIENT DIAGONAL
C  A      :MATRICE A EN ENTREE ET A=TP*A*P EN SORTIE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC     1994    TEL : 93 74 94 71
C  D'APRES     : TPAP1D 
C  ...................................................................
      COMPLEX VAL,A,XMAX1,XMAX3,X, XMAX,XMAX2,ADIMAX
      DIMENSION MBCL5(*),NOEUD(*),NDLE(*),VAL(*),MUDL(*),A(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTTTT(29),IMPRE,IFILL(3)
C 100 FORMAT(' TYPE 4 : A ',I6,'( ', G16.7,',',G16.7,')')               #GB
C 101 FORMAT(' TYPE 3 : X=(',G15.7,',',G15.7,')   JA0MAX=',             #GB
C    +         I6,'IAU1=',I6,'IA=',I6)                                  #GB
C 102 FORMAT(' TYPE 3 : X=(',G15.7,',',G15.7,')',                       #GB
C    +        2('A',I6,'(',G16.7,',',G16.7,')'),'I1=',I5,'I2=',I5)      #GB
C 104 FORMAT(' TYPE 1 : I=',I6,' INDL=',I6,' I1=',I6,' I2=',I6)         #GB
C 106 FORMAT(' TYPE 2 : I1=',I6,' JMAMAX=',I6,                          #GB
C    +       'XMAX=(',G15.7,',',G15.7,')  A',I6,'(',G16.7,',',G16.7,')')#GB
C 107 FORMAT(' TYPE 6,7 : JMIMAX=',I6,'ADIMAX=(',D15.7,',',D15.7,')  A',#GB
C    +      I6,'(',G16.7,',',G16.7,')')                                 #GB
C  20 FORMAT(' %% ERROR TPAP1C : A COEFFICIENT OF TYPE 6 FORGOTTEN J=', #GB
C    +        I4,' JNDL=',I6,' IAM=', I6/)                              #GB
C1000 FORMAT(1X,' %% ERROR TPAP1C ')                                    #GB
  100 FORMAT(' TYPE 4 : A ',I6,'( ', G16.7,',',G16.7,')')               #F
  101 FORMAT(' TYPE 3 : X=(',G15.7,',',G15.7,')   JA0MAX=',             #F
     +         I6,'IAU1=',I6,'IA=',I6)                                  #F
  102 FORMAT(' TYPE 3 : X=(',G15.7,',',G15.7,')',                       #F
     +        2('A',I6,'(',G16.7,',',G16.7,')'),'I1=',I5,'I2=',I5)      #F
  104 FORMAT(' TYPE 1 : I=',I6,' INDL=',I6,' I1=',I6,' I2=',I6)         #F
  106 FORMAT(' TYPE 2 : I1=',I6,' JMAMAX=',I6,                          #F
     +       'XMAX=(',G15.7,',',G15.7,')  A',I6,'(',G16.7,',',G16.7,')')#F
  107 FORMAT(' TYPE 6,7 : JMIMAX=',I6,'ADIMAX=(',D15.7,',',D15.7,')  A',#F
     +      I6,'(',G16.7,',',G16.7,')')                                 #F
   20 FORMAT(' %% ERREUR TPAP1C : UN COEFFICIENT DE TYPE 6 OUBLIE J=',  #F
     +        I4,' JNDL=',I6,' IAM=', I6/)                              #F
 1000 FORMAT(1X,' %% ERREUR TPAP1C')                                    #F
C
C     LE PLUS GRAND COEFFICIENT DE LA R.L EST PLACE EN 1-ERE POSITION
C
      CALL CMAXRC(MBCL5,NOEUD,NDLE,VAL)
C
C     INITIALISATIONS DES VARIABLES DU D.L ASSOCIE AU PLUS GRAND COEFFIC
C
      NDLMAX= NDLE(1)
      JA0MAX=MUDL(NDLMAX)
      JA1MAX= MUDL(NDLMAX+1)
      JHMAX= JA1MAX-JA0MAX-1
      JMIMAX= NDLMAX-JHMAX
      JMAMAX=MIN0(NTDL,NDLMAX+LBDPDL)
      XMAX=VAL(1)
      XMAX1=CMPLX(1.,0.)/XMAX
      XMAX2=XMAX*XMAX
      XMAX3=CMPLX(1.,0.)/XMAX2
      ADIMAX=A(JA1MAX)
C
C     TRAITEMENT DES COLONNES DES D.L DE LA R.L EXCEPTEE LA 1-ERE
C
              DO 3 J=2,N
              JNDL=NDLE(J)
              JA0= MUDL(JNDL)
              JA1=MUDL(JNDL+1)
C              JH=JA1-JA0-1     OPTIMI
C              JMI=JNDL-JH     OPTIMISEUR
C             TYPE 4 PARTIEL (CF TYPE 1 ET 3)
                   DO 4 I=2,N
                   INDL=NDLE(I)
                   IF(INDL.GT.JNDL) GOTO 4
                   IA=JA1-JNDL+INDL
                   A(IA)=A(IA)+ADIMAX * VAL(I)*VAL(J)*XMAX3
    4              CONTINUE
              IF(IMPRE.LT.0) WRITE (IMPRIM,100) IA, A(IA)
C
C             TRAITEMENT DU TYPE 3 EN 2 ETAPES
C             LA 1-ERE DE JMIMAX A MIN(JNDL,NDLMAX).PAS DE SYMETRIE.
C
              X=-VAL(J)/XMAX
              IAU=MIN0(JNDL,NDLMAX)
C             HAUTEUR A TRAITER SANS SYMETRIE
              IAU1=IAU - JMIMAX +1
C             PROTECTION DU TYPE 5
              IF (IAU.EQ.NDLMAX) IAU1= IAU1-1
              IF(IAU1) 3,5,6
    6         IA= JA1 + JMIMAX - JNDL-1
                   DO 7 I= 1,IAU1
                   A(IA+I)=A(IA+I)+X * A(JA0MAX+I)
    7              CONTINUE
              IF(IMPRE.LT.0) WRITE (IMPRIM,101) X,JA0MAX,IAU1,IA
C
C             SAUT DES COEFFICIENTS DE TYPE 5
C
    5         CONTINUE
C              IF(IAU.EQ. NDLMAX) IAU1= IAU1+1   OPTIMISEUR
C
C             TRAITEMENT DU TYPE 3 DE NDLMAX+1 A MIN (JNDL, JMAMAX)
C
              I1= NDLMAX+1
              I2= MIN0(JNDL,JMAMAX)
              IF(I1.GT.I2) GOTO 3
                   DO 9 I= I1,I2
                   IAM=IAIJ1(NDLMAX,I,MUDL)
                   IF(IAM.EQ.0) GOTO 9
                   IA=JA1-JNDL + I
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
              I1=MAX0(INDL,JMIMAX)
              I2=MIN0(INDL+LBDPDL,JMAMAX)
              IF(I1.GT.I2) GOTO 10
                   DO 11 J=I1,I2
C                  PROTECTION DU TYPE 7
                   IF(J-NDLMAX) 12,11,13
   12              IAM= JA1MAX-NDLMAX +J
                   GOTO 14
   13              IAM= IAIJ1(NDLMAX,J,MUDL)
                   IF(IAM.LE.0) GOTO 11
   14              IA= IAIJ1(INDL,J,MUDL)
                   IF(IA.LE.0) GOTO 11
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
              IAM= IAIJ1 (NDLMAX,J,MUDL)
              IF(IAM.EQ.0) GOTO 17
              A(IAM)=A(IAM)*XMAX1
   17         CONTINUE
      IF(IMPRE.LT.0) WRITE (IMPRIM,106) I1,JMAMAX,XMAX,IAM,A(IAM)
C
C     TRAITEMENT DU TYPE 5 COMPTE TENU DU TRAITEMENT FAIT DES TYPES 8 ET
C
              DO 18 J=2,N
              JNDL= NDLE (J)
              IF(JNDL.LE.NDLMAX) GOTO 18
              IAM= IAIJ1(NDLMAX,JNDL,MUDL)
              IF(IAM.GT.0) GOTO 19
              WRITE (IMPRIM,20) J, JNDL,IAM
              WRITE(IMPRIM,1000)
              CALL ARRET(1000) 
C
   19         A(IAM)=A(IAM)-VAL(J)*ADIMAX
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
              IAM=JA1MAX-NDLMAX + INDL
              A(IAM)= A(IAM)-VAL(I)*ADIMAX
   23         CONTINUE
      IF(IMPRE.LT.0) WRITE (IMPRIM,107) JMIMAX,ADIMAX,IAM,A(IAM)
C
   21 RETURN
      END
