      SUBROUTINE AKHH8(NOE,PERMU1,PERMU2,INON)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SI AUCUN CHANGEMENT N'INTERVIENT INON=0
C  ---
C  PARAMETRES D'ENTREE :
C                            NOE .
C                            PERMU1 (=PER1) , PERMU2 (=PER2)
C  PARAMETRES DE SORTIE :
C                            INON .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      INTEGER INON,NOE,PERMU1,PERMU2
      DIMENSION PERMU1(*),PERMU2(*)
      DO 1 I=1,NOE
      IF(PERMU1(I).NE.PERMU2(I)) GO TO 2
    1 CONTINUE
      INON=0
      GO TO 3
    2 INON=1
    3 RETURN
      END
