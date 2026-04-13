      INTEGER FUNCTION IDICHO(CRIT,N,VAL)
      INTEGER N
      INTEGER CRIT(N),VAL
C     CHERCHE A ENCADRER PAR DICHOTOMIE LA VALEUR VAL DANS CRIT 
C     CRIT EST TRIE EN ORDRE CROISSANT
C     IN:
C       CRIT,N,VAL
C     OUT:
C       IDICHO = INDEX DANS CRIT  SI ON A TROUVE A ENCADRER VAL
C             = 0 SI VAL < CRIT(1)
C             = N SI VAL > CRIT(N)  
C       ON A LA RELATION:
C           INDX=IDICHO(CRIT,N,VAL)
C       CRIT(INDX) <= VAL < CRIT(INDX+1)
C-----------------------------------------------------------------------
      INTEGER HAUT,BAS,MIL

      IDICHO=0   
      IF(N.LE.0)THEN
        RETURN
      ENDIF
      HAUT=N+1
      BAS=0
      MIL=(HAUT+BAS)/2   
1     CONTINUE
      IF(VAL.EQ.CRIT(MIL))THEN
        IDICHO=MIL
        RETURN
      ELSEIF(VAL.LT.CRIT(MIL))THEN
        HAUT=MIL
      ELSE
        BAS=MIL
      ENDIF
      MIL=(HAUT+BAS)/2
      IF(MIL.NE.BAS)THEN
        GOTO 1
      ELSEIF(BAS.EQ.HAUT-1)THEN
        IDICHO=BAS
      ELSEIF(VAL.GT.CRIT(MIL))THEN
        IDICHO=N
      ENDIF
      END
