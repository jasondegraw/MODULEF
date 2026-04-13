      SUBROUTINE TUFEAR (NA,M,IFEUIL,IFEPRE)
C ********************************************************************
C BUT: ETANT DONNE UNE FEUILLE DE L'ARBRE, ON LA TUE ET ON REDEFINIT
C      L'ARBRE DU GRAPHE
C
C  IN:C  IN:NA=TABLEAU DU GRAPHE
C     IFEUIL=NUMERO DE LA FEUILLE
C  IN-OUT:M=TABLEAU DE TRAVAIL
C  OUT: IFEPRE=NUMERO DE L'AUTRE SOMMET DE L'ARC
C
C *******************************************************************8
C
C PROGRAMMEUR : HECHT INRIA
C             : CARDOT INRIA 1985
C ******************************************************
      DIMENSION NA(2,*),M(*)
      COMMON /IMPRES/ NFIMP,IMPRE
      IDEB=M(IFEUIL)+1
      IFIN=M(IFEUIL+1)
      DO 20 I=IDEB,IFIN
       IF(M(I).EQ.0) GOTO 20
       IARC=M(I)
       IFEPRE=ABS(NA(1,IARC))
       IF(IFEPRE.EQ.IFEUIL) THEN
         IFEPRE=ABS(NA(2,IARC))
         NA(1,IARC)=-IFEPRE
         NA(2,IARC)= IFEUIL
       END IF
       IF(IMPRE.GT.9) WRITE (NFIMP,1001) IARC,IFEUIL,IFEPRE
 1001 FORMAT(' TUER FEUILLE : ARC ',I6,' FEUILLE ',I4,
     +       ' AUTRE SOMMET ',I5)
       M(I)=0
       JDEB=M(IFEPRE)+1
       JFIN=M(IFEPRE+1)
       DO 10 J=JDEB,JFIN
        IF(M(J).EQ.IARC) M(J)=0
   10    CONTINUE
       RETURN
   20  CONTINUE
      PRINT 300,IFEUIL
  300 FORMAT(' STOP DANS TUFEAR CAR IFEUIL = ',I9,' N''EST PAS UNE
     + FEUILLE DE L''ARBRE'//)
      CALL ARRET(85)
      STOP
      END
