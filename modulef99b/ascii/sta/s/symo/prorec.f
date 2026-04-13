      SUBROUTINE PROREC(CLAIR,CPRO,LPRO,IPRO,ISTAR)
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
      CHARACTER*(*) CLAIR
      INTEGER NOMPRO(2),CPRO(LPRO)
      CHARACTER*8 REPONS
C
  100 IF (ISTAR.EQ.0) THEN
         WRITE (*,1000) CLAIR
      ELSE
         WRITE (*,2000) CLAIR
      END IF
      READ  (*,'(A)') REPONS
      IF (REPONS.EQ.' ') THEN
         IPRO = 0
         RETURN
      END IF
      IF (REPONS.EQ.'*') THEN
         IPRO = -1
         RETURN
      END IF
C
C RECHERCHE DE NOMPRO DANS CPRO
      READ (REPONS,'(2A4)') NOMPRO
      DO 200 II = 1,LPRO,2
         IF (NOMPRO(1) .NE. CPRO(II))   GOTO 200
         IF (NOMPRO(2) .NE. CPRO(II+1)) GOTO 200
         IPRO = (II + 1) / 2
         RETURN
  200 CONTINUE
C
      WRITE (*,3000) REPONS
      GOTO 100
C
C1000 FORMAT (/1X,A,' ?   (OR RETURN=QUIT)')                            #GB
C2000 FORMAT (/1X,A,' ?   (OR *=COMPLETE LIST, RETURN=QUIT)')           #GB
C3000 FORMAT (/1X,'NAME UNKNOWN : ',A)                                  #GB
C
 1000 FORMAT (/1X,A,' ?   (OU RETURN=QUITTER)')                         #F
 2000 FORMAT (/1X,A,' ?   (OU *=LISTE COMPLETE, RETURN=QUITTER)')       #F
 3000 FORMAT (/1X,'NOM INCONNU : ',A)                                   #F
C
      END
