      SUBROUTINE T1T2PL(M,NTYP,IA1,L1,NOMS,IAS,LS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   T1T2PL : METTRE BOUT A BOUT 2 TABLEAUX
C   ------   ' NOMS = NOMS + NOM1 '
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M     : LE SUPER TABLEAU
C  NTYP  : TYPE COMMUN DE NOMS ET DE NOM1
C  IA1,L1: SON ADRESSE ET SA LONGUEUR ( NOMBRE DE VARIABLES )
C  NOMS  : NOM DU TABLEAU QUE L'ON RALLONGE
C  IAS,LS: SON ADRESSE ET SA LONGUEUR ( NOMBRE DE VARIABLES )
C  OUT :
C  ---
C  IAS,LS: MIS A JOUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : PL GEORGE 1983
C   MODIFICATIONS: JL. DESBIOLLES (EPF-LAUSANNE) 1989
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      CALL TYPMOT(NTYP,NBREMO)
      LSS  = LS * NBREMO
      L11  = L1 * NBREMO
      LS   = LS + L1
      CALL READRE(NTYP,':TMP',IAT,LS,M,NRET)
      CALL TRTATA(M(IAS),M(IAT),LSS)
      IAS  = IAT
      IAT  = IAS + LSS
      CALL TRTATA(M(IA1),M(IAT),L11)
      CALL TUER(CHAR4(NOMS),M)
      CALL RENOMM(':TMP',CHAR4(NOMS),IAS,LS,M)
      END
