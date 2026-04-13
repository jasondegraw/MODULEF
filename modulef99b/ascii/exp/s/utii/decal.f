      SUBROUTINE DECAL(IA,NTYP,NREST)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECALER L ADRESSE IA A UN MULTIPLE DU NBRE DE MOTS DE LA
C  ---  VARIABLE DE TYPE NTYP (1,2,3,4=> 1 MOT) (5,6=>2) (7=>4 )
C       AJOUTE A NREST
C       EN SORTIE IA = MULTIPLE(NBRE MOTS NTYP) + NREST
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A PERRONNET LAN189 ET IRIA PARIS OCTOBRE 1976
C  ...................................................................
      IF(NTYP.LE.4) RETURN
      CALL TYPMOT(NTYP,NBREMO)
      JJ1 = IA / NBREMO
      JJ2 = IA - JJ1*NBREMO
      IF (NREST.EQ.JJ2) RETURN
      IA = NBREMO*(JJ1+1) + NREST
      END
