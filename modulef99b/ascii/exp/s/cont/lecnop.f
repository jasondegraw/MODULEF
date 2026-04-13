      SUBROUTINE LECNOP (M)
C
C***********************************************************************
C     BUT : LECTURE DES NOMS DE FICHIERS ET NUMEROS DE NIVEAUX DES
C           S.D.E. NOPO DES DIFFERENTS ETAGES DE GRILLE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4,NOM*72,NOMSD
      LOGICAL         EXISTE
      INTEGER         M(*),ETAGE
      COMMON /CTFMMG/ IBID2,TFMM1,NBGRIL,CTFMM2(8)
      COMMON /ALNOPO/ NENOPO, NNOP0,IANOP0,LNOP0, NNOP1,IANOP1,LNOP1,
     .                        NNOP2,IANOP2,LNOP2, NNOP3,IANOP3,LNOP3,
     .                        NNOP4,IANOP4,LNOP4, NNOP5,IANOP5,LNOP5
C
C - - TABLEAUX DES NOMS DE FICHIERS ET DES NIVEAUX
C
      CALL READRE (4,'*NO1',IANOM,18*NBGRIL,M,NSS)
      CALL READRE (1,'*NI1',IANIV,   NBGRIL,M,NSS)
C
      IMPRE = IINFO ('BAVARD')
      IF (IMPRE.LE.10)  CALL BAVARD (0)
      IDEC = 0
      DO 1 ETAGE=0,NBGRIL-1
      CALL LIBCAR (NOM)
      EXISTE = .FALSE.
      INQUIRE (FILE=NOM,EXIST=EXISTE)
      IF (.NOT.EXISTE)  THEN
         WRITE (IINFO ('I'),'(//''  %% ERREUR LECNOP : LE FICHIER :''/1X
     .,A/20X,''N''''EXISTE PAS...'')')  NOM
         CALL ARRET (110)
      END IF
      CALL IDNOTA (NOM,M(IANOM+IDEC))
*
      M(IANIV+ETAGE) = ETAGE
      CALL ANEMZO (M,1)
      CALL ACABAM (M,1,0)
      M(IANIV+ETAGE) = M(IANOP0+29)
*
    1 IDEC = IDEC+18
      IF (IMPRE.LE.10)  CALL BAVARD (IMPRE)
C
C - - VERIFICATION DES NUMEROS DE NIVEAUX
C
      ETAGE = -1
    2 ETAGE = ETAGE+1
      IF (ETAGE.LT.NBGRIL-1)  THEN
         NIVEAU = M(IANIV+ETAGE)
         DO 3 NIVO=ETAGE+1,NBGRIL-1
         IF (NIVEAU.EQ.M(IANIV+NIVO))  THEN
            WRITE (IINFO ('I'),'(//'' %%  ERREUR LECNOP :''/'' LES S.D. 
     .- NOPO, GRILLES D''''ETAGES '',I3,'' ET '',I3,'' ONT LE MEME NUMER
     .O - DE NIVEAU : '',I3)')  ETAGE,NIVO,NIVEAU
            CALL ARRET (111)
         END IF
    3    CONTINUE
         GOTO 2
      END IF
C
      END
