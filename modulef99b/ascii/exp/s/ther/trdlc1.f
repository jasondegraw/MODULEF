         SUBROUTINE TRDLC1(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                     NDSDE,X,Y,SUR,LSUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR THERMIQUE
C   ---   PLEINE  .
C   PARAMETRES D''ENTREE :
C   --------------------
C   NOCAL  : 1 POUR LE PREMIER PASSAGE,INITIALISATIONS A FAIRE, 2 SINON
C   NOTELM : 1 ISOTROPE MATRICE DE MASSE PLEINE     ( + 20 )
C            2 ISOTROPE MATRICE DE MASSE DIAGONALE  ( + 20 )
C            < 0  ANISOTROPE                        ( - 20 )
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE MASSE
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE SES INDICES
C   NSTOC  : > 0 MATRICE SYMETRIQUE
C            = 0         DIAGONALE
C            < 0         NON SYMETRIQUE
C   NDSDE  : NUMERO DE SOUS-DOMAINE DE L''ELEMENT
C   X,Y    : COORDONNEES DES POINTS DE  L''ELEMENT
C   SUR    : TABLEAU CONTENANT LES DONNEES SURFACIQUES
C   LSUR   : LONGUEUR DE SUR ( EN MOTS ) .
C   PARAMETRE RESULTAT :
C   -------------------
C   AE    :  MATRICE DE RAIDEUR PLEINE .
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : THIERRY DUMONT /LAN LYON 1/JANVIER 1991/
C  ....................................................................
      DIMENSION AE(3,3),X(*),Y(*),SUR(2,*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,DELTA,
     $        AM(3,3),DW(3,2),HMAX,G(3,3),SVITS(6),ZE(3,3),RESTE(973)
C
      NMMAST = 9
      NSTOC  = -1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 2
         LSUR   = 6
         RETURN
      END IF
      IF ( INDICS .LE. 0 ) THEN
           IF( ABS(NOTELM(1)) .GE. 20 ) THEN
                LONG=2
                N=0
                DO 5 I=1,3
                     CALL SPUTTH('VITE',NDSDE,X(I),Y(I),N,LONG,SUR(1,I))
5               CONTINUE
                CALL SCOPY(6,SUR,1,SVITS,1)
           ENDIF
           CALL TXDLC1(X,Y,SUR)
      ELSE IF( ABS(NOTELM(1)) .GE. 20 ) THEN
           CALL SCOPY(6,SVITS,1,SUR,1)
      END IF
C
      CALL AZEROR(3,3,1,ZE)
C----TERMES "UPWIND" :
      DO 10 K=1,3
       DO 20 L=1,3
        DO 30 M=1,2
         DO 40 N=1,2
           UU=SUR(M,K)*SUR(N,L)
           DO 50 J=1,3
             DO 60 I=1,3
                ZE(I,J)=ZE(I,J) + UU* (
     $                            AM(K,L)*DW(J,M)*DW(I,N) +
     $                            AM(K,I)*DW(J,M)*DW(L,N) +
     $                            AM(J,L)*DW(K,M)*DW(I,N) +
     $                            AM(J,I)*DW(K,M)*DW(L,N) )
60           CONTINUE
50         CONTINUE
40       CONTINUE
30      CONTINUE
20     CONTINUE
10    CONTINUE
C---* HMAX + TERMES "NORMAUX" :
      CALL SCOPY(9,G,1,AE,1)
      CALL SAXPY(9,HMAX,ZE,1,AE,1)
*
      END
