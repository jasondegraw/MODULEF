      SUBROUTINE DRW3TX(TAIL,SENS,JEUX)
      REAL TAIL,SENS
      INTEGER JEUX
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : DEFINI TAILLE ,ORIENTATION ET JEUX DE CARACTERES DU TEXTE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      INTEGER IBID(1)
      REAL TTAIL(1),SSENS(1),BIDON
C
      TXTAIL=TAIL
      TXSENS=SENS
      TXJEUX=JEUX
      TTAIL(1)=TAIL
      SSENS(1)=SENS
      CALL PERFGN(8,TTAIL,SSENS,BIDON,JEUX,0,0,IBID,' ')
      END
