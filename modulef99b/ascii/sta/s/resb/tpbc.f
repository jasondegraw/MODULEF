      SUBROUTINE TPBC(N,MBCL5,NOEUD,NDLLE,VAL,NTDL,NDSM,B,B1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                        SP  TPBC
C                        --------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT:  PRODUIT  B1=TP*B  P MATRICE DE CHANGEMENT DE BASE  LORS
C  -----  D'UNE RELATION  LINEAIRE (R.L) ENTRE D.L
C         VERSION COMPLEXE SIMPLE PRECISION
C
C  PARAMETRES D'ENTREE:
C  ---------------------
C  N     : NBRE DE COEFFICIENTS DE LA R.L
C  MBCL5 : TABLEAU CONTENANT N,(NO NOEUD,NO D.L,I=1,N) DE LA R.L
C  NOEUD : NO DES NOEUDS ASSOCIES AUX N D.L DE LA R.L
C  NDLLE : NO GLOBAL DES D.L DE LA R.L
C  VAL   : VALEUR DES N COEFFICIENTS DE LA R.L ( COMPLEXE)
C  NTDL  : NBRE TOTAL DES D.L OU B(NDSM,NTDL)
C  NDSM  : NBRE DE SECONDS MEMBRES
C  B     : LES NDSM SECONDS MEMBRES DE NTDL D.L DECLARES A 1 DIMENSION
C
C  PARAMETRES DE SORTIE:
C  ---------------------
C  B1    :  B1= TP* B    B1(NDSM,NTDL) 1 DIMENSION DANS LE PROGRAMME
C
C  ATTENTION: B1 DOIT ETRE INITIALISE A B SOUS PEINE D'ERREUR
C  ----------
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC    1994         TEL : 93 74 94 71 
C  D'APRES : TPBD 
C ......................................................................
      COMPLEX VAL,B,B1,VALMAX
      DIMENSION MBCL5(*),NOEUD(N),NDLLE(N),VAL(N),B(*),B1(*)
C
      CALL CMAXRC(MBCL5,NOEUD,NDLLE,VAL)
C
      VALMAX=1.D0/VAL(1)
      IB0=(NDLLE(1)-1)*NDSM
C
C     TRAITEMENT DE B(I,NDLMAX) 1=<I=<NDSM
C
              DO 1 I=1,NDSM
              B1(IB0+I)=B(IB0+I)*VALMAX
    1         CONTINUE
C
C     TRAITEMENT    DE B(I,J)  J APPARTIENT A LA R.L 1=<I=<NDSM
C
              DO  2 J=2,N
              IBM= (NDLLE(J)-1)*NDSM
                   DO  3  I=1,NDSM
                   IBM= IBM+1
                   B1(IBM)=B(IBM)-VAL(J)*B1(IB0+I)
    3              CONTINUE
    2         CONTINUE
C
      END
