      SUBROUTINE CLATRI(M,NIVO,VTG,NFNDL1,NINDL1,NFATRI,NIATRI,NFB,NIB,
     +                  NFBDCL,NIBDCL,NFATRS,NIATRS,NFBS,NIBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PRISE  EN COMPTE DES CONDITIONS AUX LIMITES
C  ---   STOCKAGE MODE SYMETRIQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   M    : TABLEAU DE TRAVAIL DE LM MOTS
C   NIVO : 0 => CONDITIONS AUX LIMITES SUR A SEULEMENT
C               ET BLOCAGE  A(IA)=VTG
C          1 => CONDITIONS AUX LIMITES SUR B SEULEMENT
C               ET BLOCAGE  B(IB)=VTG*V
C          2 => CONDITIONS AUX LIMITES SUR A ET B
C               ET BLOCAGE  A(IA)=A(IA)*VTG , B(IB)=A(IA)*VTG*V
C          3 => CONDITIONS AUX LIMITES SUR A ET B PAR TRANSFERT DE
C               A(I,J)*V DANS B(J) PUIS A(I,I)=VTG I NO DU D.L BLOQUE
C               A(I,J)=0.  POUR I DIFFERENT DE J ,B(I)=V*VTG
C          4 => CONDITIONS AUX LIMITES SUR A SEULEMENT
C               A(I,I)=VTG, A(I,J)=0. POUR J DIFFERENT DE I
C   VTG   : VALEUR DE MULTIPLICATION DES COEFFICIENTS DIAGONAUX DES D.L
C           BLOQUES
C   NF(NI)SD : NUMERO DE FICHIER ET NIVEAU DES SDE NDL1 ATRI B BDCL
C                                          DES SDS ATRI ET B
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C  MODIFICATION : AOUT 90 +
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*), NZATRI(16),NZBDCL(22),NZB(16)
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
 100  FORMAT(1X,78('&')/' FIN DU MODULE CLATRI'/1X,78('&')/)
 110  FORMAT(' OPTION DE TRAITEMENT     (NIVO) : ',I6,/,
     +       ' VALEUR DE PENALISATION    (VTG) : ',G15.7,/,
     +       ' S.D.E. NDL1 (NFNDL1 ET NINDL1 ) : ',2I6,/,
     +       ' S.D.E. ATRI (NFATRI ET NIATRI ) : ',2I6,/,
     +       ' S.D.E. B    (NFB    ET NIB    ) : ',2I6,/,
     +       ' S.D.E. BDCL (NFBDCL ET NIBDCL ) : ',2I6,/,
     +       ' S.D.S. ATRI (NFATRS ET NIATRS ) : ',2I6,/,
     +       ' S.D.S. B    (NFBS   ET NIBS   ) : ',2I6,/)
 120  FORMAT(' %% ERREUR CLATRI : LE NOMBRE DE BLOC DOIT ETRE 1 ')
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
C
      IF (IMPRE.GT.2) WRITE (IMPRIM,110) NIVO,VTG,NFNDL1,NINDL1,NFATRI,
     +                                   NIATRI,NFB,NIB,NFBDCL,NIBDCL,
     +                                   NFATRS,NIATRS,NFBS,NIBS
C
C     ADRESSAGE DE LA S.D. ATRI
C
      IF (NIVO.NE.1) THEN
         CALL SDREST(M,'ATRI',NFATRI,NIATRI,NZATRI,16,NCATRI,ICATRI)
         IAATR2 = M(ICATRI+8)
         NTYT   = M(IAATR2)
C         M1     = M(IAATR2+2)     OPTIM
         ND     = M(IAATR2+8)
         NOE    = M(IAATR2+9)
         IF (NFATRI.GT.0) THEN
            READ (NFATRI) LE,(M(M(ICATRI+14)+I-1),I=1,LE)
            M(ICATRI) = M(ICATRI)+1
         ENDIF
C
C        COPIE EVENTUELLE SI NIVEAU DIFFERENT
C
         IF (NIATRI.NE.NIATRS) THEN
            CALL COPISD(M,'ATRI',5,NIATRI,NCATRI,ICATRI,NIATRS,NCATRS,
     +                  ICATRS)
            CALL INICSD(M,'ATRI',NIATRS,NZATRI,16,NCATRS,ICATRS)
         ELSE
C
            M(M(ICATRI+2)+30) = M(M(ICATRI+2)+30)+1
            NCATRS = NCATRI
            ICATRS = ICATRI
         ENDIF
         IF (M(M(ICATRI+8)+4).NE.1) THEN
            WRITE (IMPRIM,120)
            STOP
         ENDIF
      ENDIF
C
C     ADRESSAGE DE LA S.D. B
C
      IF (NIVO.NE.0 .AND. NIVO.NE.4) THEN
         CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB,ICB)
         IAB2  = M(ICB+8)
         NDSM  = M(IAB2+2)
         NOE   = M(IAB2+6)
         ND    = M(IAB2+8)
         NTYTB = M(IAB2)
         IF (NFB.GT.0) THEN
            READ (NFB) LE,(M(M(ICB+14)+I-1),I=1,LE)
            M(ICB) = M(ICB)+1
         ENDIF
C
C        COPIE EVENTUELLE SI NIVEAU DIFFERENT
C
         IF (NIB.NE.NIBS) THEN
            CALL COPISD(M,'B   ',5,NIB,NCB,ICB,NIBS,NCB1,ICB1)
            CALL INICSD(M,'B   ',NIBS,NZB,16,NCB1,ICB1)
            GOTO 1000
         ENDIF
         M(M(ICB+2)+30) = M(M(ICB+2)+30)+1
         NCB1 = NCB
         ICB1 = ICB
      ENDIF
C
C     ADRESSAGE DE LA S.D. BDCL
C
 1000 CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,NCBDCL,ICBDCL)
      IABCL2 = M(ICBDCL+8)
      NCLRL  = M(IABCL2+2)
      NOPFI  = M(IABCL2+3)
C
C     INITIALISATION DE LA S.D. NDL1
C
      NOE1 = NOE+1
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
      IF (NIVO.EQ.0 .OR. NIVO.EQ.4) NDSM = 0
      IF (NTYT.NE.5) THEN
         CALL CLATRR(M,M(M(ICATRI+14)),M(M(ICB+14)),M(M(ICBDCL+11)),
     +               M(M(ICBDCL+14)),NFBDCL,ND,VTG,NDSM,NOE,NIVO,
     +               NZBDCL(2))
      ELSE
         CALL CLATRD(M,M(M(ICATRI+14)),M(M(ICB+14)),M(M(ICBDCL+11)),
     +               M(M(ICBDCL+14)),NFBDCL,ND,VTG,NDSM,NOE,NIVO,
     +               NZBDCL(2))
      ENDIF
      IF (NCLRL.GT.0) THEN
C
C        BLOCAGE DES RELATIONS LINEAIRES ENTRE D.L
C
         IF (NTYT.EQ.2) THEN
            CALL CLATLR(M,M(M(ICBDCL+17)),M(M(ICBDCL+20)),M(ICBDCL+20),
     +                  NCLRL,NFBDCL,NOPFI,NDSM,NOE,NTDL,IMPRE,NIVO,VTG,
     +                  M(M(ICATRI+14)),M(M(ICB+14)),M(M(ICB+14)),NMA)
         ELSE
            CALL CLATLD(M,M(M(ICBDCL+17)),M(M(ICBDCL+20)),M(ICBDCL+20),
     +                  NCLRL,NFBDCL,NOPFI,NDSM,NOE,NTDL,IMPRE,NIVO,VTG,
     +                  M(M(ICATRI+14)),M(M(ICB+14)),M(M(ICB+14)),NMA)
         ENDIF
      ENDIF
C
C     TRANSFERT DE LA SDS B
C
      IF (NIVO.NE.0 .AND. NIVO.NE.4) THEN
         NMEB   = 0
         M(ICB) = 0
         CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCB1,ICB1,NMEB)
         CALL TYPMOT(NTYTB,NBREMO)
         IF (NFBS.GT.0) THEN
            LE = NDSM*M(M(ICB+8)+3)*NBREMO
            WRITE (NFBS) LE,(M(M(ICB+14)+I-1),I=1,LE)
            M(ICB) = M(ICB)+1
         ENDIF
      ENDIF
C
C     TRANSFERT DE LA S.D. ATRI
C
      IF (NIVO.NE.1) THEN
         NMEATR    = 0
         M(ICATRI) = 0
         CALL SDSAUV(M,'ATRI',NFATRS,NIATRS,M(ICATRI),16,NCATRS,ICATRS,
     +               NMEATR)
         CALL TYPMOT(NTYT,NBREMO)
         IF (NFATRS.GT.0) THEN
            LE = M(M(ICATRI+8)+2)*NBREMO
            WRITE (NFATRS) LE,(M(M(ICATRI+14)+I-1),I=1,LE)
            M(ICATRI) = M(ICATRI)+1
         ENDIF
      ENDIF
C
      IF (IMPRE.NE.0) WRITE (IMPRIM,100)
      END
