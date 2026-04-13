      SUBROUTINE IMPRCF (BDC3,BDC4,NNCV,TRIGOG,NBNZA,IDNC,RTVCU,NBGROU,
     .                   NBNOD,TVCUL,NBORD,PAS,IDNF,XMU,G,NTYP,ITRAV)
C
C=======================================================================
C     BUT : PROBLEMES DE CONTACT/FROTTEMENT :
C           IMPRESSION DES DONNEES RELATIVES AUX NOEUDS TRAITES DANS
C           UNE BASE LOCALE (NORMALE,TANGENTE), NOEUDS DE CONTACT ET
C           FROTTEMENT.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      CHARACTER*23     TXT
      LOGICAL          MIXBLR
      INTEGER          DEB,DEBC,DEBF,DEB0,FIN,FINC,FINF,FIN0,ZONE
      INTEGER          BDC3(3,*),IDNC(2,NBNC),IDNF(2,*),ITRAV(*),
     .                 NBGROU(NBZC),NBNOD(NBZC,*),NBNZA(2,NBZC),
     .                 NBORD(2,NBZC),NNCV(2,NBNC),NTYP(*)
      REAL             PAS(NBZC),RTVCU(NBZC),TVCUL(NBZC,*)
      DOUBLE PRECISION BDC4(*),G(*),TRIGOG(4,NBZC),XMU(*)
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1(3),NBZC,NBZF,NBNC,NBNF,CTFPA2(6)
      COMMON /CTFLOG/  CTFLO1(6),MIXBLR,CTFLO2(8)
C
      IW    = IINFO ('I')
      IMPRE = IINFO ('BAVARD')
C
      WRITE (IW,'(/8X,72(1H+)/8X,''* NOEUDS TRAITES EN REPERE LOCAL (NOR
     .MALE,TANGENTE)''//10X,''NOMBRE DE ZONES  DE CONTACT               
     .-'',I28/10X,''NOMBRE DE NOEUDS DE CONTACT               '',I28)')
     .       NBZC,NBNC
      IF (NBZF.GT.0)  THEN
         WRITE (IW,'(10X,''NOMBRE DE ZONES  DE FROTTEMENT            '',
     .I28/10X,''NOMBRE DE NOEUDS DE FROTTEMENT            '',I28)')
     .    NBZF,NBNF
      END IF
C
C - - DESCRIPTION ZONE PAR ZONE
C
      FINC = 0
      FINF = 0
      DO 1 ZONE=1,NBZC
      NBNDZC = NBNZA(1,ZONE)
      NBNDZF = NBNZA(2,ZONE)
      DEBC   = FINC+1
      FINC   = FINC+NBNDZC
      NREFZ  = NNCV(2,DEBC)
      TXT    = '  CONTACT'
      IF (NBNDZF.GT.0)  TXT = '  CONTACT ET FROTTEMENT'
*
      WRITE (IW,'(//10X,''ZONE'',I3,''  REFERENCE'',I4,''  ANGLE (OX,N) 
     .- '',G10.3,A/10X,22(1H-),''  NOMBRE DE NOEUDS'',I30)')
     .         ZONE,NREFZ,SNGL (TRIGOG(1,ZONE)),TXT,NBNDZC
      IF (IMPRE.GE.10)  THEN
         WRITE (IW,'(18X,''NUMEROS DES NOEUDS :  '',8I5/(15X,13I5))')
     .         (NNCV(1,I),I=DEBC,FINC)
      END IF
*
      CALL TOUCHE (ZONE,DEBC,FINC,NNCV,RTVCU,NBGROU,NBNOD,TVCUL,
     .             NBORD,PAS)
*
      IF (NBNDZF.GT.0)  THEN
         DEBF = FINF+1
         FINF = FINF+NBNDZF
         CALL FROTTE (ZONE,DEBF,FINF,NBNDZC,NBNDZF,IDNC,IDNF,XMU,G,
     .                NBNZA,ITRAV,ITRAV)
      END IF
*
      IF (MIXBLR)  CALL MIXTE (ZONE,DEBC,FINC,NNCV,IDNF,NBNZA,BDC3,
     .                         BDC4,ITRAV)
    1 CONTINUE
C
C - - IMPRESSION DES CARACTERISTIQUES DES EQUATIONS DE 
C     CONTACT/FROTTEMENT
C
      CALL IMTYPE (NTYP)
C
      END
