      SUBROUTINE AKHH1(CAS,N,MUNE,NVOI,MAT1,MAT2,LB,TEST)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU PROFIL ET DE LA LARGEUR DE BANDE DU TABLEAU .
C  ---
C  PARAMETRES D'ENTREE  :    CAS=0 SI ON CALCULE LA L.B DE DEPART.
C                                1 , SINON .
C                            N EST LE NOMBRE DE NOEUDS .
C                            MAT1 REPRESENTE PERMU1 OU PERM11 .
C                            MAT2 REPRESENTE PERMU2 OU PERM12 .
C                            MUNE  ET  NVOI  .
C  PARAMETRES DE SORTIE  :
C                            LARG EST LA LARGEUR DE BANDE .
C                            PROF EST LE PROFIL .
C                            LB SERA SOIT PROF , SOIT LARG .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      INTEGER PROF,MAX,INF,CAS,MAT1,MAT2,MUNE,NVOI,N
      INTEGER LARG,LB,TEST
      DIMENSION MUNE(*),NVOI(*),MAT1(*),MAT2(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,
     +IMPRE,IMPLEC,INILEC,IFILL
      COMMON /AKHHCM/ MOD,NPRO,NLARG
  100 FORMAT('0',10X,'PROF = ',I10,5X,'LARG = ',I10)
  150 FORMAT('0',10X,'PROF INITIAL = ',I10,5X,'LARG INITIALE = ',I10)
      LARG=0
      PROF=0
      DO 60 I=1,N
      MAX=MAT2(NVOI(MUNE(MAT1(I))))
      INF=MAT2(NVOI(MUNE(MAT1(I))))
      K=MUNE(MAT1(I)+1)-MUNE(MAT1(I))
      DO 40 J=2,K
      L=MAT2(NVOI(MUNE(MAT1(I))+J-1))
      IF(L.EQ.0) GO TO 60
      IF(MAX-L) 10,20,20
   10 MAX=L
   20 IF(INF-L) 40,40,30
   30 INF=L
   40 CONTINUE
      IF(PROF-MAX+INF)50,60,60
   50 LARG=MAX-INF+1
      PROF=PROF+LARG
   60 CONTINUE
      IF(IMPRE.LT.8) GO TO 90
      IF(CAS.EQ.1) GO TO 80
      WRITE (IMPRIM,150) PROF,LARG
       GO TO 90
   80 WRITE (IMPRIM,100) PROF,LARG
   90 IF(TEST.EQ.1) GO TO 92
      LB=PROF
      GO TO 95
   92 LB=LARG
   95 NPRO=MIN(PROF,NPRO)
      NLARG=MIN(LARG,NLARG)
      END
