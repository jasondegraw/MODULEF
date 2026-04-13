      SUBROUTINE AKHHAT(M,NOCODE,NITER,NFNOPE,NINOPE,NFNOPS,NINOPS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ALGORITHME DE RENUMEROTATION, AFIN DE MINIMISER LA LARGEUR
C  ---   DE BANDE D'UNE MATRICE DONNEE OU D'UN RESEAU EN TENANT
C        COMPTE DES SYMETRIES POSSIBLES, D'APRES L'ARTICLE
C        G E O R G E S  A K H R A S  ET  G O U R I   D H A T T  9
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C  M     : SUPER-TABLEAU
C  NOCODE: 0 RENUMEROTATION DES NOEUDS SEULEMENT
C          1 RENUMEROTATION DES NOEUDS ET DES ELEMENTS
C  NITER : NOMBRE D'ITERATIONS DE LA METHODE (1 OU 2 EN GENERAL)
C  NFNOPE: NUMERO DU FICHIER DE LA S.D.E NOPO
C  NINOPE: NUMERO DE FICHIER DE LA S.D.E NOPO
C  PARAMETRES DE SORTIE :
C  ----------------------
C  NF(NI)NOPS: NUMERO DU FICHIER ET NIVEAU DE LA S.D.S NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER, LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      CHARACTER*4 CHAR4
      INTEGER NOE,CAS,FAC,MOD,IT,NITER,LABA,IOUI
      INTEGER TEST
      DIMENSION M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,
     +       IMPRE,IMPLEC,INILEC,IFILL
      COMMON/ALNOPO/NENOPO,NNOPO,IANOPO,LNOPO,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON /AKHHCM/ MOD,NPRO,NLARG
 1000 FORMAT(1X,78('&')/' MODULE AKHHAT : ',20A4/1X,78('&'))
 9000 FORMAT(1X,78('&')/' FIN DU MODULE AKHHAT  '/1X,78('&'))
   95 FORMAT(' *********  BOUCLE  NUMERO  : ',I6)
  100 FORMAT(' ****************************************************')
  102 FORMAT(' RENUMEROTATION DES NOEUDS'/)
  104 FORMAT(' NOMBRE D''ITERATIONS      (NITER) : ',I6/
     +       ' S.D.E. NOPO ( NFNOPO ET NINOPO ) : ',2I6/
     +       ' S.D.S. NOPO ( NFNOPO ET NINOPO ) : ',2I6)
  124 FORMAT(' PROFIL FINAL  : ',I6,
     +       10X,'1/2 LARGEUR DE BANDE FINALE : ',I6)
C
C TEST  : = 0 SI LE PROFIL EST PRIVILEGIE
C           1 SI LA LARGEUR DE BANDE EST PRIVILEGIEE .
      TEST = 0
C **********************************************************************
C   ETABLISSEMENT DU TABLEAU NVOI DES VOISINS DE CHAQUE NOEUD
C MUNE EST LE POINTEUR DE NVOI ,
C MUNE(I)  :  ADRESSE DANS NVOI DU PREMIER VOISIN DU NOEUD I  .
C **********************************************************************
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1000) NTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,104) NITER,NFNOPE,NINOPE,
     +                    NFNOPS,NINOPS
      CALL TAVOIS(M,NFNOPE,NINOPE,MUNE,IAMUNE,NVOI,IANVOI)
C **********************************************************************
C  INITIALISATION DES TABLEAUX UTILISES DANS LE SOUS-PROGRAMME .
C  IA(NOM DE TABLEAU)  =  ADRESSE DANS M DE CE TABLEAU
C **********************************************************************
   55 NOE=M(IANOP2+14)
C      NX=M(IANOP2+4)
      L=NOE
      CALL READRE(1,':PER',IAPER1,2*NOE,M,NSORTI)
      CALL READRE(1,':PE1',IAPE11,2*NOE,M,NSORTI)
      CALL READRE(1,':IVN',IAIVNN,NOE,M,NSORTI)
      CALL READRE(2,':ISS',IAISSO,NOE,M,NSORTI)
      CALL READRE(2,':APP',IAAPPO,NOE,M,NSORTI)
      CALL READRE(2,':ISE',IAISEO,L,M,NSORTI)
      IAPER2=IAPER1+NOE
      IAPE12=IAPE11+NOE
      DO 11 I=1,NOE
         M(IAPER1+I-1) = I
         M(IAPER2+I-1) = I
         M(IAPE11+I-1) = I
   11 M(IAPE12+I-1)=I
C
C **********************************************************************
C     DEBUT DE L'ALGORITHME .
C
      CAS=0
      FAC=0
C      IT=0
      MOD=0
C
C **********************************************************************
C  DETERMINATION DU PROFIL ET DE LA 1/2 LARGEUR DE BANDE .
C **********************************************************************
C
      CALL AKHH1(CAS,NOE,M(IAMUNE),M(IANVOI),M(IAPE11),M(IAPE12),
     +           LABA,TEST)
C
      DO 5 I=1,4
    5 M(IAIVNN+I-1)=LABA
      MOD=MOD+1
      NLARG=LABA
      NPRO=LABA
      CAS=1
      DO 1 IT=1,NITER
      IF (IMPRE.NE.0) WRITE (IMPRIM,95) IT
C
C **********************************************************************
C  APPLICATION DU MODULE SPAN
C **********************************************************************
C
      CALL AKHH3(NOE,M(IAMUNE),M(IANVOI),M(IAPE11),M(IAPE12),
     +           LABA,M(IAISSO),CAS,TEST)
      CALL AKHH2(NOE,M(IAPER1),M(IAPER2),M(IAIVNN),LABA,
     +           M(IAPE11),M(IAPE12))
      CALL AKHH7(M(IAIVNN),MOD,IOUI)
C
      IF(IOUI.EQ.1) GO TO 10
C
C **********************************************************************
C  APPLICATION DU CRITERE PONDERATION
C **********************************************************************
C
      CALL AKHH4(NOE,M(IAMUNE),M(IANVOI),M(IAPE11),M(IAPE12),
     +           LABA,M(IAAPPO),CAS,TEST)
      CALL AKHH2(NOE,M(IAPER1),M(IAPER2),M(IAIVNN),LABA,
     +           M(IAPE11),M(IAPE12))
      CALL AKHH7(M(IAIVNN),MOD,IOUI)
C
      IF(IOUI.EQ.1) GO TO 10
      CALL AKHH8(NOE,M(IAPER1),M(IAPE11),INON)
      IF(INON.EQ.0) GO TO 1
   10 MOD=MOD+1
      IF(MOD.LE.4) GO TO 41
      MOD=4
      M(IAIVNN)=M(IAIVNN+1)
      M(IAIVNN+1)=M(IAIVNN+2)
      M(IAIVNN+2)=M(IAIVNN+3)
   41 M(IAIVNN-1+MOD)=LABA
      IF(FAC.EQ.0) GO TO 2
      IF(M(IAIVNN-1+MOD).GE.M(IAIVNN-2+MOD)) GO TO 3
    2 IF(IT-NITER) 20,3,3
   20 FAC=1
C
C **********************************************************************
C  APPLICATION DU CRITERE PONDERATION
C **********************************************************************
C
      CALL AKHH4(NOE,M(IAMUNE),M(IANVOI),M(IAPE11),M(IAPE12),
     +           LABA,M(IAAPPO),CAS,TEST)
      CALL AKHH2(NOE,M(IAPER1),M(IAPER2),M(IAIVNN),LABA,
     +           M(IAPE11),M(IAPE12))
      CALL AKHH7(M(IAIVNN),MOD,IOUI)
C
      IF(IOUI.EQ.1) GO TO 30
C
C **********************************************************************
C  APPLICATION DU CRITERE SOMME
C **********************************************************************
C
      CALL AKHH5(NOE,M(IAMUNE),M(IANVOI),M(IAPE11),M(IAPE12),
     +           LABA,M(IAISEO),CAS,TEST)
      CALL AKHH2(NOE,M(IAPER1),M(IAPER2),M(IAIVNN),LABA,
     +           M(IAPE11),M(IAPE12))
      CALL AKHH7(M(IAIVNN),MOD,IOUI)
C
      IF(IOUI.EQ.1) GO TO 30
      CALL AKHH8(NOE,M(IAPER1),M(IAPE11),INON)
      IF(INON.EQ.0) GO TO 2
   30 MOD=MOD+1
      IF(MOD.LE.4) GO TO 42
      MOD=4
      M(IAIVNN)=M(IAIVNN+1)
      M(IAIVNN+1)=M(IAIVNN+2)
      M(IAIVNN+2)=M(IAIVNN+3)
   42 M(IAIVNN-1+MOD)=LABA
      IF(M(IAIVNN-1+MOD).GE.M(IAIVNN-2+MOD)) GO TO 1
    1 CONTINUE
    3 IF(IMPRE.LT.2) GO TO 86
      WRITE (IMPRIM,124) NPRO,NLARG
C  SUPPRESSION DES TABLEAUX INUTILES DANS M .
   86 CALL TUER(':IVN',M)
      CALL TUER(':APP',M)
      CALL TUER(':ISS',M)
      CALL TUER(':ISE',M)
      CALL TUER(':PE1',M)
C
C RENUMEROTATION
      CALL RENUM1(M,NOCODE,M(IAMUNE),M(IANVOI),M(IAPER2),
     +            0,NINOPE,NFNOPS,NINOPS)
      CALL TUER(CHAR4(MUNE),M)
      CALL TUER(CHAR4(NVOI),M)
      CALL TUER(':PER',M)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,9000)
      END
