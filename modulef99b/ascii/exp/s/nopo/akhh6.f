      SUBROUTINE AKHH6(N,MAT1,MAT2,A)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RANGER LES ELEMENTS DE X PAR ORDRE CROISSANT
C  ---
C  PARAMETRES D'ENTREE :
C                            NOE
C                            AA EST LE TABLEAU A TRIER
C                            MAT1 (=PE11) ET MAT2 (=PE12) INITIAUX
C  PARAMETRES DE SORTIE :
C                            AA TABLEAU TRIE
C                            MAT1 (=PE11) ET MAT2 (=PE12) APRES TRI
C                   BBBB   ET   TTTT  SONT DES TABLEAUX INTERMEDIAIRES .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      EXTERNAL AKHH64
      INTEGER N,AKHH64,SEU,SEP,I,J,IS,JS,NI,PI(40),PA,SE
      INTEGER MAT1,MAT2
      DIMENSION MAT1(*),MAT2(*),A(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,
     +IMPRE,IMPLEC,INILEC,IFILL
      DATA SE/15/
  500 FORMAT(' TABLEAU  : ANCIEN NO => NOUVEAU NO DU NOEUD'/
     +1X,43('-'))
  600 FORMAT(9(I5,' => ',I5))
      NI=0
      IF(N-1.LE.SE) GO TO 1000
      I=1
      J=N
  100 CONTINUE
      CALL AKHH61(AKHH64,I,J,PA,N,MAT1,MAT2,A)
      SE=PA
      IF(SE-I.GT.J-SE) GO TO 130
      IS=SE+1
      JS=J
      J=SE-1
      GO TO 300
  130 IS=I
      JS=SE-1
      I=SE+1
  300 IF(JS-IS.LE.SE) GO TO 400
      NI=NI+2
      PI(NI)=IS
      PI(NI-1)=JS
  400 IF(J-I.GT.SE) GO TO 100
      IF(NI.EQ.0) GO TO 1000
      I=PI(NI)
      J=PI(NI-1)
      NI=NI-2
      GO TO 100
 1000 CONTINUE
      CALL AKHH62(N,AKHH64,MAT1,MAT2,A)
       IF(IMPRE.LT.8) GO TO 900
      WRITE (IMPRIM,500)
      WRITE (IMPRIM,600) (K,MAT2(K),K=1,N)
  900 RETURN
      END
