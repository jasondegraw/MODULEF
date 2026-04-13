      SUBROUTINE FROTTE (ZONE,DEBF,FINF,NBNDC,NBNDF,IDNC,IDNF,XMU,G,
     .                   NBNZA,ITRAV,TRAV)
C
C=======================================================================
C     BUT : IMPRESSION DES DONNEES RELATIVES AU FROTTEMENT POUR UNE ZONE
C           DE FROTTEMENT DETERMINEE.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR
      INTEGER          DEBC,FINC,DEBF,FINF,ZONE
      INTEGER          IDNC(2,NBNC),IDNF(2,NBNF),ITRAV(*),NBNZA(2,NBZC)
      REAL             TRAV(*)
      DOUBLE PRECISION G(*),XMU(NBZF)
      COMMON /CTFPAR/  NTDL,CTFPA1(4),NBZC,NBZF,NBNC,NBNF,CTFPA2(6)
      COMMON /CTFLOG/  CTFLO1(5),ACTGFR,CTFLO2(9)
      COMMON /CTFMMG/  CTFMM1(2),NBGRIL,CTFMM2(8)
C
      IW = IINFO ('I')
C
C - - TYPE DE LA ZONE DE FROTTEMENT
C
      IF (ACTGFR)  THEN
         WRITE (IW,'(/18X,''FROTTEMENT DE COULOMB'')')
      ELSE
         WRITE (IW,'(/18X,''FROTTEMENT DE TRESCA'')')
      END IF
C
C - - COEFFICIENT DE FROTTEMENT ET SEUILS INITIAUX
C
      WRITE (IW,'(18X,''COEFFICIENT DE FROTTEMENT '',G13.6)')
     .                  SNGL (XMU(ZONE))
*
      IF (.NOT.ACTGFR)  THEN
         IF (NBGRIL.LE.1)  THEN
            WRITE (IW,'(18X,''SEUILS DE GLISSEMENT INITIAUX POUR LES NOE
     .UDS DE CETTE ZONE''/18X,''DANS L''''ORDRE NUMEROTATION CROISSANTE 
     .- :''/(18X,5G12.4))')  (SNGL (G(I)),I=1,NBNF)
         ELSE
            DO 1 I=1,NBNF
            IEQ = 2*IDNF(1,I)
    1       TRAV(I) = SNGL (G(IEQ))
            WRITE (IW,'(18X,''SEUILS DE GLISSEMENT INITIAUX POUR LES NOE
     .UDS DE CETTE ZONE''/18X,''DANS L''''ORDRE NUMEROTATION CROISSANTE
     .- :''/(18X,5G12.4))')  (TRAV(I),I=1,NBNF)
         END IF
      END IF
C
C - - LISTE DES NOEUDS DE CONTACT DE LA ZONE QUI NE SONT PAS DECLARES
C - - DE FROTTEMENT
C
      IF (NBNDF.LT.NBNDC)  THEN
         FINC = 0
         DO 2 I=1,ZONE
         DEBC = FINC+1
    2    FINC = FINC+NBNZA(1,I)
*
         NBN = 0
         DO 5 I=DEBC,FINC
         ND    = IDNC(1,I)
         INDIC = 0
         DO 3 J=DEBF,FINF
         IF (IDNF(1,J).EQ.ND)  THEN
            INDIC = 1
            GO TO 4
         END IF
    3    CONTINUE
    4    IF (INDIC.EQ.0)  THEN
            NBN = NBN+1
            ITRAV(NBN) = ND
         END IF
    5    CONTINUE
         IF (NBN.GT.0)  THEN
            WRITE (IW,'(18X,''NUMEROS DES NOEUDS DE CONTACT ET NON DE FR
     .OTTEMENT :'',2I5/(10X,14I5))')  (ITRAV(I),I=1,NBN)
         END IF
      END IF
C
      END
