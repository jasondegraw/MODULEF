      SUBROUTINE CONVR (XXN,NC,BUFFER)
C
C  CONVERSION D'UN REEL EN CODE CARACTERE TEKTRO
C
      CHARACTER *(*) BUFFER
C
      IF (ABS(XXN).LT.0.00001) THEN
         JEXP = 0
         JMANT = 0
      ELSE
         JEXP = LOG(ABS(XXN)) / LOG(2.0) - 14
         JMANT = XXN * (2.0 ** (-JEXP))
      ENDIF
C
C      RESULT = JMANT * (2.0 ** JEXP)
C      PRINT*,'RESULT= ',RESULT
C
      BUFFER(1:7) = '       '
      NC = 1
      CALL CONVI (JMANT, NMANT, BUFFER(NC:NC+2))
      NC = NC + NMANT
      CALL CONVI (JEXP, NEXP, BUFFER(NC:NC+2))
      NC = NC + NEXP - 1
      END
