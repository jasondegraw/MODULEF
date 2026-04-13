      SUBROUTINE TABPSI (M,NFB,IATAB)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C              SP TABPSI
C              **********
C
C     BUT : CREER LE TAB. 4HAAAA CONTENANT LES VALEURS DE PSI AUX NOEUDS
C     -----
C
C     PE :  M   : SUPERTABLEAU
C     ----  NFB : NO DE SUPPORT DE LA SDB CONTENANT PSI  (<=0)
C
C     PS :  IATAB : ADRESSE DS M DU TABLEAU 4HAAAA
C     ----
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PH. CAUSSIGNAC , EPFL , AVRIL 80 .
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /ALB/ NEB(16)
      COMMON /XALER/ X1(3),NOE,X2(9)
  100 FORMAT(//,' ERREUR DS TABPSI : NFB EST POSITIF ')
C
      IF (NFB)  3,2,1
    1 WRITE (IMPRIM,100)
      STOP
C
C     CAS NFB=0 : COPIER B4 SUR 4HAAAA
C
    2 IATAB=0
      CALL READRE (2,'AAAA',IATAB,NOE,M(1),NS)
      CALL TRTATA (M(NEB(15)),M(IATAB),NOE)
      RETURN
C
C     CAS NFB<0 : RENOMMER LE TAB B4
C
    3 CALL SDREST (M,'B   ',NFB,2,NEB,16,NCS,IACS)
      CALL LEB4 (M(1),NFB)
      CALL RENOMM (CHAR4(NEB(14)),'AAAA',IATAB,L,M)
      CALL TUERSD (M,'B   ',2,1)
      END
