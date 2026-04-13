      SUBROUTINE POIARB (NA,NBA,NBS,M,LM)
C ********************************************************************
C
C BUT: CONSTRUCTION D'UN TABLEAU DONNANT LES NUMEROS D'ARETES
C       (POUR LES ARETES APPARTENANT A L'ARBRE).
C       CONTENANT UN SOMMET DONNE DU GRAPHE NA
C
C IN: NA=TABLEAU DU GRAPHE AVEC LA CONVENTION DONNEE DANS ORDARB
C     NBA=NOMBRE D'ARETES
C     NBS=NOMBRE DE SOMMETS
C IN-OUT: M TABLEAU DE TRAVAIL DE LONGUEUR LM
C
C ********************************************************************
C
C PROGRAMMEUR : HECHT INRIA
C             : CARDOT INRIA 1985
C ******************************************************
      DIMENSION NA(2,NBA),M(LM)
      COMMON /IMPRES/ NFIMP,IMPRE
      LM1=NBS+1
      IF(LM.LE.LM1)  GOTO 10000
      DO 10 IS=1,NBS+1
   10  M(IS)=0
      DO 20 IA=1,NBA
       IF(NA(1,IA).LT.0) THEN
         IS=IABS(NA(1,IA))+1
         M(IS)=M(IS)+1
         IS=IABS(NA(2,IA))+1
         M(IS)=M(IS)+1
       END IF
   20  CONTINUE
      M(1)=NBS+1
      DO 30 I=2,NBS+1
       M(I)=M(I)+M(I-1)
   30  CONTINUE
      LM1=M(NBS+1)
      IF(LM.LT.LM1) GOTO 10000
      LM=LM1
      DO 40 I=NBS+2,LM
       M(I)=0
   40  CONTINUE
      DO 70 IA=1,NBA
       IF(NA(1,IA).LT.0) THEN
         DO 60 J=1,2
          IS=IABS(NA(J,IA))
          IDEB=M(IS)+1
          IFIN=M(IS+1)
          DO 50 I=IDEB,IFIN
           IF(M(I).NE.0) GOTO 50
           M(I)=IA
           GOTO 60
   50      CONTINUE
          CALL ARRET(85)
          STOP
   60    CONTINUE
       END IF
   70  CONTINUE
       IF(IMPRE.GT.8) THEN
        WRITE(NFIMP,8000)
 8000 FORMAT(' IMPRESSION DE POIARB : ' /)
        DO 80 IS=1,NBS
         IDEB=M(IS)+1
         IFIN=M(IS+1)
   80    WRITE (NFIMP,8010) IS,IFIN,(M(I),I=IDEB,IFIN)
 8010    FORMAT(I5,I9,/13(I6))
         WRITE (NFIMP,8020)
 8020 FORMAT(' FIN IMPRESSION   POIARB')
      END IF
      RETURN
10000 PRINT 10001,LM,NBS,LM1
10001 FORMAT(' STOP DANS POIARB : CAS M(',I9,') EST SOUS DIMENSION'/
     +' NBS = ',I9,' LM1 = ',I9//)
      CALL ARRET(85)
      STOP
      END
