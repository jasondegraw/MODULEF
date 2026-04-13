      SUBROUTINE AKHH7(IVN,MOD,IOUI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IL EVITE AU PROGRAMME DES BOUCLES INUTILES
C  ---
C  PARAMETRES D'ENTREE :
C                             IVN , MOD
C  PARAMETRES DE SORTIE :
C                            IOUI = 1 SI LES 4 DERNIERS PROFILS SONT IDE
C                                   0 SINON .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      INTEGER IVN,MOD,IOUI
      DIMENSION IVN(*)
      N=MOD
      IF(MOD.LT.4)GO TO 3
      I1=IVN(N)
      I2=IVN(N-1)
      I3=IVN(N-2)
      I4=IVN(N-4)
      IF((I1.EQ.I2).AND.(I1.EQ.I3)) GO TO 1
      IF((I1.EQ.I3).AND.(I1.EQ.I4)) GO TO 1
    3 IOUI=0
      GO TO 2
    1 IOUI=1
    2 RETURN
      END
