      FUNCTION INCANO(NOM,NB,ICAR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : INJECTE NUMALP(NB) EN ICAR-IEME POSITION DANS NOM
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  NOM  : NOM CODE SUR 4 CARACTERES
C  NB   : NOMBRE A TRANSFORMER PAR NUMALP
C  ICAR : INDICE DU CARACTERE A PLACER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : LAUG PATRICK - IRIA - 29/09/77
C  ...................................................................
      CHARACTER*4 NOM
      CHARACTER*1 NUMALP
      INCANO = INCAPA(NOM,NUMALP(NB),ICAR)
      END
