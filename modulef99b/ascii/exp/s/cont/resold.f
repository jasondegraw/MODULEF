      SUBROUTINE RESOLD (M)
C
C***********************************************************************
C     BUT : RESOUDRE LE PROBLEME D'ELASTICITE PAR UNE METHODE DIRECTE,
C           EN L'ABSENCE DE CONTACT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUIN 1990                    :
C-----------------------------------------------------------------------
C
      LOGICAL          PROF
      INTEGER          M(*)
      COMMON /ALMUA /  NEMUA , NMUA0,IAMUA0,LMUA0, NMUA1,IAMUA1,LMUA1,
     .                         NMUA2,IAMUA2,LMUA2, NMUA3,IAMUA3,LMUA3,
     .                         NMUA4,IAMUA4,LMUA4, NMUA5,IAMUA5,LMUA5
      COMMON /ALB   /  NEB   , NB__0,IAB__0,LB__0, NB__1,IAB__1,LB__1,
     .                         NB__2,IAB  2,LB__2, NB__3,IAB__3,LB__3,
     .                         NB__4,IAB__4,LB__4
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFLOG/  PROF,CTFLO1(14)
C
      IMPRE = IINFO ('BAVARD')
      IW    = IINFO ('I')
      IF (IMPRE.GT.0)  WRITE (IW,'(1X,72(''&'')/'' MODULE RESOLD : RESOL
     .UTION PAR UNE METHODE DIRECTE''///)')
C
C - - RECUPERATION DE LA MATRICE A POUR LA RESOLUTION
C
      CALL ANEMZO (M,11)
      IF (PROF)  THEN
         WRITE (IW,'(/10X,''METHODE L*D*(TRANSPOSE L)'')')
      ELSE
         WRITE (IW,'(///''  %% ERREUR RESOLD : AMAT NON PREVUE...'')')
         CALL ARRET (301)
      END IF
C
C - - RECUPERATION DU SECOND MEMBRE SMCL (B-R) POUR LA RESOLUTION
C
      CALL ANEMZO (M,10)
      IASMCL = IAB__4
C
C - - RECUPERATION DU VECTEUR DEPLACEMENTS UNT (B-S) POUR LA RESOLUTION
C
      CALL ANEMZO (M,12)
      IAUNT  = IAB__4
C
C - - RESOLUTION L*D*(TRANSPOSE L)
C
      EPS    = 1.D-12
      NENTRE = 0
      IMPRIM = 0
C
      CALL CRMC1D (M(IAMUA4),M(IAMUA5),NTDL,EPS,NENTRE,IMPRIM,
     .             M(IAMUA5),NRETOU)
C
      IF (NRETOU.EQ.1)  THEN
         WRITE (IW,'(/''  %% CRMC1D ERREUR : UN PIVOT EST NUL...'')')
         CALL ARRET (209)
      END IF
C
      NDSM   = 1
      NIVEAU = 3
C
      CALL DRCR1D (M(IAMUA4),M(IAMUA5),M(IASMCL),NTDL,NDSM,NIVEAU,
     .             M(IAUNT ))
C
C - - TERMINAISON DU TRAVAIL
C
      CALL ACABAM (M,11,0)
      CALL ACABAM (M,12,1)
      CALL ACABAM (M,10,0)
C
      IF (IMPRE.GT.0)  WRITE (IW,'(//'' FIN DU MODULE RESOLD''/1X,72(''&
     .'')/)')
C
      END
