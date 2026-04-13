      SUBROUTINE REFE06(M,NR,*)
C ======================================================================
C BUT : LES COORDONNEES D'UN POINTE ( INTERACTIF )
C ======================================================================
C ENTREE : RIEN
C SORTIE :
C     NR = NOMBRE DE RETURN 1 RESTANT
C     * : RETURN DE REMONTE DE L'ARBRE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA AVRIL 1988
C ======================================================================
C
      INTEGER M(*)
      REAL P1(3),P2(3)
      CHARACTER*20 ITEM,CODE,CAR*1,BUFFER*100
C
   10 FORMAT(' >> POINT EXTERIEUR')
   20 FORMAT(' >> ARETE NUMERO: ',I5,' DE REFERENCE: ' ,I3 )
   30 FORMAT('> ARETE: ',I5,' REFERENCE: ' ,I3 )
C
      IMP = IINFO('I')
      NR = 0
C
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL RACTIV('G',1)
C
      CALL ADDARB(1,'INFO ARETE')
      CALL AFFMEN('MENU VIDE')
      CALL AFFMEN('MENU QUITTER')
C
   1  CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
C
C
      IF ( ITEARB .EQ. 1 )THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         NR = ITEARB - 2
         CALL SUBARB(1)
         RETURN 1
C
      ELSE IF ( CODE .EQ. 'Q' ) THEN
         NR = 0
         CALL SUBARB(1)
         RETURN 1
C
      ELSE
         CALL ACQARE(X,Y,NUARE,NREFAR,P1,P2,M)
C
         IF ( NUARE .EQ. -1 ) THEN
            CALL REFECO('> POINT EXTERIEUR')
            GOTO 1
         ENDIF
C
         WRITE(IMP,20) NUARE , NREFAR
         BUFFER = ' '
         WRITE(BUFFER,30) NUARE , NREFAR
         CALL REFECO(BUFFER)
         GOTO 1
C
      ENDIF
C
      END
