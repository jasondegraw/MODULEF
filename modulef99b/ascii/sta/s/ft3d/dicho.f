      INTEGER FUNCTION DICHO(CRIT,N,VAL)
      INTEGER N
      REAL CRIT(N),VAL
C     CHERCHE A ENCADRER PAR DICHOTOMIE LA VALEUR VAL DANS CRIT 
C     CRIT EST TRIE EN ORDRE CROISSANT
C     IN:
C       CRIT,N,VAL
C     OUT:
C       DICHO = INDEX DANS CRIT  SI ON A TROUVE A ENCADRER VAL
C             =0 SI VAL < CRIT(1)
C             =N SI VAL > CRIT(N)  
C       ON A LA RELATION:
C           INDX=DICHO(CRIT,N,VAL)
C       CRIT(INDX) <= VAL < CRIT(INDX+1)
C--------------------------------------------------------------------
      INTEGER HAUT,BAS,MIL

      DICHO=0   
      IF(N.LE.0)THEN
        RETURN
      ENDIF
      HAUT=N+1
      BAS=0
      MIL=(HAUT+BAS)/2   
1     CONTINUE
      IF(VAL.EQ.CRIT(MIL))THEN
        DICHO=MIL
        RETURN
      ELSEIF(VAL.LT.CRIT(MIL))THEN
        HAUT=MIL
      ELSEIF(VAL.GT.CRIT(MIL))THEN
        BAS=MIL
      ENDIF
      MIL=(HAUT+BAS)/2
      IF(MIL.NE.BAS)THEN
        GOTO 1
      ELSEIF(BAS.EQ.HAUT-1)THEN
        DICHO=BAS
      ELSEIF(VAL.GT.CRIT(MIL))THEN
        DICHO=N
      ENDIF
      END
