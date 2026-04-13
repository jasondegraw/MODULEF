      SUBROUTINE NIVLIB(M,NOMSD,NILIB,NOMBRE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECHERCHE DE NOMBRE NIVEAUX LIBRES POUR LA S.D. DE TYPE NOMSD
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  NILIB  : PLUS PETIT NIVEAU LIBRE SUIVI DES NOMBRE-1 AUTRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGES LAN189 PARIS FEVRIER 1979
C  ...................................................................
      DIMENSION M(*)
      CHARACTER*4 CHAR4,NOMSD
    2 FORMAT(/' %% ERREUR NIVLIB : 0 NIVEAU LIBRE POUR LA S.D. ',A4)
      NOMTSC=INCAPA(NOMSD,'%',4)
      NBRE=1
      DO 1 I=1,36
      NILIB=36-I
      NOMTSC=INCANO(CHAR4(NOMTSC),NILIB,3)
      CALL TROUVE(NTYP,CHAR4(NOMTSC),IA,L,NUMC,M)
      IF ((IA.EQ.0).AND.(NBRE.GE.NOMBRE)) RETURN
      IF (IA.EQ.0) NBRE=NBRE+1
      IF (IA.NE.0) NBRE=1
    1 CONTINUE
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,2) NOMSD
      STOP
      END
