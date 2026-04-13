      INTEGER FUNCTION DICHOI(CRIT,N,VAL)
      INTEGER N
      INTEGER CRIT(N),VAL
C     RECHERCHE PAR DICHOTOMIE  LA VALEUR VAL DANS CRIT 
C     CRIT EST TRIE EN ORDRE CROISSANT
C     IN:
C       CRIT,N,VAL
C     OUT:
C       DICHOI = INDEX DANS CRIT  SI ON A TROUVE  VAL
C             = 0 SI VAL PAS TROUVE
C       UTILISATION
C           INDX=DICHOI(CRIT,N,VAL)
C-----------------------------------------------------------------------
      INTEGER HAUT,BAS,MIL

      DICHOI=0   
      IF(N.LE.0)THEN
        RETURN
      ENDIF
      HAUT=N+1
      BAS=0
      MIL=(HAUT+BAS)/2   
1     CONTINUE
      IF(VAL.EQ.CRIT(MIL))THEN
C       ON A TROUVE EXACTEMENT LA VALEUR
        DICHOI=MIL
        RETURN
      ELSEIF(VAL.LT.CRIT(MIL))THEN
        HAUT=MIL
      ELSE   !   VAL > CRIT(MIL)
        BAS=MIL
      ENDIF
      MIL=(HAUT+BAS)/2
      IF(MIL.NE.BAS)THEN
        GOTO 1
      ENDIF
      END
