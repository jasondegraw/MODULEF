      SUBROUTINE GEONOP(M,NFGEOM,NIGEOM,NFNOPO,NINOPO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSFORME UNE S.D. GEOM EN UNE S.D. NOPO
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE:
C     M : LE SUPER TABLEAU
C     NF(NI)NOPO  : NUMERO DE FICHIER NOPO DE SORTIE ET SON NIVEAU
C     NF(NI)GEOM  : NUMERO DE FICHIER GEOM D'ENTREE ET SON NIVEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA 1988
C ......................................................................
C
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      INTEGER KELEM(100),EFRONT,NZNOPO(19),NZGEOM(25)
C
      COMMON/ALGEOM/NGEOM,NGEO0,IAGEO0,LGEO0,NGEO1,IAGEO1,LGEO1,
     +                    NGEO2,IAGEO2,LGEO2,NGEO3,IAGEO3,LGEO3,
     +                    NGEO4,IAGEO4,LGEO4,NGEO5,IAGEO5,LGEO5,
     +                    NGEO6,IAGEO6,LGEO6,NGEO7,IAGEO7,LGEO7
C
      COMMON/ALNOPO/NNOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                    NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                    NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NNOPO),(NZGEOM(1),NGEOM)
 1000 FORMAT (1X,78('&')/' MODULE GEONOP : '/1X,78('&')/)
 1001 FORMAT (1X,78('&')/' FIN DU MODULE GEONOP '/1X,78('&'))
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      IF (IMPRE .NE. 0) WRITE(IMPRIM,1000)
C
C
C    RESTITUTION DE LA S.D. GEOM D'ENTREE
C    ------------------------------------
      CALL SDREST(M,'GEOM',NFGEOM,NIGEOM,NZGEOM,25,NCGEOM,ICGEOM)
C
      CALL INICSD(M,'NOPO',NINOPO,NZNOPO,19,NCNOPO,ICNOPO)
C
      LNOP0 = 32
      CALL READRE(1,CHAR4(NNOP0),IANOP0,LNOP0,M,ISORT)
      LNOP1 = 0
      IANOP1 = 0
      CALL INTAB0('NOPO',NINOPO,0,M(IANOP0))
C
      CALL MAXTAM(M,IAMAX,LMAX)
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LMAX,M,ISORT)
C
      NE = M(IAGEO2+4)
C
      NEPO  = 0
      NSEG  = 0
      NTRI  = 0
      NQUA  = 0
      NTET  = 0
      NPENT = 0
      NHEX  = 0
      NSUP  = 0
      NDSR  = 0
      NDSD  = 0
      NEF   = 0
      LONG  = 0
      LPGDN = 0
      IPF = 1
      DO 1 I = 1 , NE
         CALL GENOEL(IPF,M(IAGEO3),M(IAGEO4),M(IAGEO5),M(IAGEO7),KELEM,
     +               NBMOT,NCGE,LPGDNE,NDSDE,NDSRE,EFRONT)
C
         IF ( NCGE .EQ. 1 ) THEN
            NEPO = NEPO + 1
         ELSE IF ( NCGE .EQ. 2 ) THEN
            NSEG = NSEG + 1
         ELSE IF ( NCGE .EQ. 3 ) THEN
            NTRI = NTRI + 1
         ELSE IF ( NCGE .EQ. 4 ) THEN
            NQUA = NQUA + 1
         ELSE IF ( NCGE .EQ. 5 ) THEN
            NTET = NTET + 1
         ELSE IF ( NCGE .EQ. 6 ) THEN
            NPENT = NPENT + 1
         ELSE IF ( NCGE .EQ. 7 ) THEN
            NHEX = NHEX + 1
         ELSE IF ( NCGE .EQ. 8 ) THEN
            NSUP = NSUP + 1
         ELSE
            CALL TILT
         ENDIF
C
         LPGDN = MAX(LPGDN, LPGDNE)
         NDSD = MAX(NDSD, NDSDE)
         NDSR = MAX(NDSR, NDSRE)
C         NEF = NEF + EFRONT      OPTIM
C
         CALL TRTATA(KELEM,M(IANOP5+LONG),NBMOT)
         LONG = LONG + NBMOT
    1 CONTINUE
C
      CALL READRE(1,CHAR4(NNOP5),IANOP5,LONG,M,ISORT)
C
      LNOP5 = LONG
      LNOP2 = 27
      CALL READRE(1,CHAR4(NNOP2),IANOP2,LNOP2,M,ISORT)
      M(IANOP2)   = 3
      M(IANOP2+1) = NDSR
      M(IANOP2+2) = NDSD
      M(IANOP2+3) = 1
      M(IANOP2+4) = NE
      M(IANOP2+5) = NEPO
      M(IANOP2+6) = NSEG
      M(IANOP2+7) = NTRI
      M(IANOP2+8) = NQUA
      M(IANOP2+9) = NTET
      M(IANOP2+10) = NPENT
      M(IANOP2+11) = NHEX
      M(IANOP2+12) = NSUP
C      M(IANOP2+13) = NEF
      M(IANOP2+14) = M(IAGEO2+1)
      M(IANOP2+15) = 0
      M(IANOP2+16) = 0
      M(IANOP2+17) = 0
      M(IANOP2+18) = 0
      M(IANOP2+19) = 0
      M(IANOP2+20) = 0
      M(IANOP2+21) = M(IAGEO2+1)
      M(IANOP2+22) = 2
      M(IANOP2+23) = LPGDN
      M(IANOP2+24) = 0
      M(IANOP2+25) = LONG
      M(IANOP2+26) = 1
C
      LNOP3  = 0
      IANOP3 = 0
C
      LNOP4 =  LGEO6
      CALL READRE(2,CHAR4(NNOP4),IANOP4,LNOP4,M,ISORT)
      CALL TRTATA(M(IAGEO6),M(IANOP4),LNOP4)
C
      CALL SAUCSD(M,'NOPO',NINOPO,NZNOPO,19,NCNOPO,ICNOPO)
C
      CALL IMNOPO(M,0,NINOPO,IMPRE)
      IF (NFNOPO .GT. 0) THEN
C         IACSD = 0     OPTIM
         CALL SDSAUV(M,'NOPO',NFNOPO,NINOPO,NZNOPO,19,NCNOPO,ICNOPO,MO)
      END IF
      IF (IMPRE .NE. 0) WRITE(IMPRIM,1001)
      END
