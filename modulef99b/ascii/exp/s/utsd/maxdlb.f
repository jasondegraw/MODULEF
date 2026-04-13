      SUBROUTINE MAXDLB(M,XM,DM,NFB,NIB,MAXI,NIMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRIMER PAR D.L. LOCAL LES NIMPR NOEUDS DE RESULTAT OPTIMUM
C  ---   SELON MAXI
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   EN ENTREE :
C   ---------
C   M,XM,DM    : LE SUPER TABLEAU
C   NF(NI)B    : LE FICHIER CONTENANT LA S.D.E B
C   MAXI       : CHOIX DE L OPTIMUM  + 1 LES MAXI , - 1 LES MINI
C                                      0 LES MAXI EN VALEUR ABSOLUE
C   NIMPR      : NOMBRE DE NOEUDS A IMPRIMER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  : P.L. GEORGE  INRIA MARS 1987
C ...................................................................
      CHARACTER*4 CHAR4
      DOUBLE PRECISION DM(*)
      DIMENSION M(*),XM(*),NZB(16)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      EQUIVALENCE (NEB,NZB(1))
  100 FORMAT(1X,78('&')/' MODULE MAXDLB : ',20A4/1X,78('&'))
  110 FORMAT(' %% WARNING MAXDLB : CAS NON TRAITE , STOP ')
  210 FORMAT(' %% WARNING MAXDLB : UNVAILABLE CASE , STOP ')
  120 FORMAT(/,' OPTIMUM POUR LE D.L. LOCAL NUMERO : ',I3,/)
  220 FORMAT(/,' OPTIMUM FOR THE LOCAL D.O.F. NUMBER : ',I3,/)
  130 FORMAT(' NOEUD : ',I6,' D.L. LOCAL   : ',I3,10X,G15.7)
  230 FORMAT(' NODE  : ',I6,' LOCAL D.O.F. : ',I3,10X,G15.7)
  140 FORMAT(12X,' D.L. LOCAL   : ',I3,10X,G15.7)
  240 FORMAT(12X,' LOCAL D.O.F. : ',I3,10X,G15.7)
  150 FORMAT(1X,78('&')/' FIN DU MODULE MAXDLB : '/1X,78('&'))
  250 FORMAT(1X,78('&')/' END OF MODULE MAXDLB : '/1X,78('&'))
  160 FORMAT(/,' RESULTAT POUR LE TABLEAU NUMERO : ',I6,/)
  260 FORMAT(/,' SOLUTION FOR THE TABLE NUMBER   : ',I6,/)
  170 FORMAT(' ---- CAS DE CHARGE NUMERO : ',I6, ' ----')
  270 FORMAT(' ---- LOAD''S CASE NUMBER  : ',I6, ' ----')
C
      ILANG = IINFO('LANGUE')
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,100) NTITRE
      CALL SDREST(M,'B   ',NFB,NIB,NZB,16,N1,ICB1)
      NTYT  = M(IAB2)
      NDSM  = M(IAB2+2)
      NBLOC = M(IAB2+5)
      IF (NBLOC .NE. 1) GO TO 21
      NOE   = M(IAB2+6)
      NPAGE = M(IAB2+7)
      ND    = M(IAB2+8)
      IF (ND .EQ. 0) GO TO 21
      KPAGE = 0
      NIMPR1 = MIN(NIMPR,NOE)
C
    1 CONTINUE
      KPAGE = KPAGE + 1
      IF ( ILANG .EQ. 1 ) THEN
         WRITE (IMPRIM,260) KPAGE
      ELSE
         WRITE (IMPRIM,160) KPAGE
      END IF
      IF ( NPAGE .EQ. 1 ) THEN
         IF ( NFB .GT. 0 ) THEN
            READ (NFB) LE,(M(IAB4+II-1),II=1,LE)
         END IF
      ELSE
         READ (NFB) LE,(M(IAB4+II-1),II=1,LE)
      END IF
C
C    ADRESSAGE DES TABLEAUX UTILITAIRES
C
      IF ( KPAGE .NE. 1 ) GO TO 3
      LNUME  = 3 * NOE
      CALL READRE(1,'NUME',IANUME,LNUME,M,NRET)
      IANUMS = IANUME + NOE
      IANSAV = IANUMS + NOE
C
      LONX   = NOE
      CALL READRE(2,'XTAX',IAXX,LONX,M,NRET)
C
      DO 2 J=1,NOE
         M(IANUME + J - 1) = J
    2 CONTINUE
    3 CONTINUE
      IF ( NTYT .EQ. 5 ) THEN
C     ------   CAS DOUBLE PRECISION   ------
      DO 12 J=1,ND
         IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,220) J
         ELSE
            WRITE (IMPRIM,120) J
         END IF
         DO 11 I=1,NDSM
            IF ( ILANG .EQ. 1 ) THEN
               WRITE (IMPRIM,270) I
            ELSE
               WRITE (IMPRIM,170) I
            END IF
            IF ( MAXI .EQ. 0 ) GO TO 6
            DO 5 K=1,NOE
               JJ = NDSM * ND * ( K - 1 ) + NDSM * ( J - 1 ) + I
               XM( IAXX + K - 1) = MAXI * DM( (IAB4 + 1)/2 - 1 + JJ )
    5       CONTINUE
            GO TO 8
    6       CONTINUE
            DO 7 K=1,NOE
               JJ = NDSM * ND * ( K - 1 ) + NDSM * ( J - 1 ) + I
               XM( IAXX + K - 1) = ABS( DM( (IAB4 + 1)/2 - 1  + JJ ) )
    7       CONTINUE
    8       CONTINUE
           CALL TRIAGE(M(IAXX),M(IANUME),NIMPR1,NOE,M(IANUMS),M(IANSAV))
            DO 10 NN=1,NIMPR1
               NUM = M(IANUMS + NN - 1)
               NUDL = 1
               IAB41 = (IAB4 + 1)/2 - 1 + NDSM * ND * (NUM - 1)  + I
               IF ( ILANG .EQ. 1 ) THEN
                  WRITE (IMPRIM,230) NUM,NUDL,DM(IAB41)
               ELSE
                  WRITE (IMPRIM,130) NUM,NUDL,DM(IAB41)
               END IF
               IF (ND .EQ. 1) GO TO 9
               IF ( ILANG .EQ. 1 ) THEN
             WRITE (IMPRIM,240) (NUDL,DM(IAB41+NDSM*(NUDL-1)),NUDL=2,ND)
               ELSE
             WRITE (IMPRIM,140) (NUDL,DM(IAB41+NDSM*(NUDL-1)),NUDL=2,ND)
               END IF
    9          CONTINUE
   10       CONTINUE
   11    CONTINUE
   12 CONTINUE
      IF ( KPAGE .NE. NPAGE ) GO TO 1
      ELSE
C     ------  CAS SIMPLE PRECISION  ------
      DO 22 J = 1,ND
      IF ( ILANG .EQ. 1 ) THEN
         WRITE (IMPRIM,220) J
      ELSE
         WRITE (IMPRIM,120) J
      END IF
      DO 20 I=1,NDSM
         IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,270) I
         ELSE
            WRITE (IMPRIM,170) I
         END IF
         IF ( MAXI .EQ. 0 ) GO TO 16
         DO 15 K=1,NOE
            JJ = NDSM * ND * (K - 1 ) + NDSM * ( J - 1 ) + I
            XM( IAXX + K - 1 ) = MAXI * XM( IAB4 + JJ - 1 )
   15    CONTINUE
         GO TO 18
   16    CONTINUE
         DO 17 K=1,NOE
            JJ = NDSM * ND * (K - 1 ) + NDSM * ( J - 1 ) + I
            XM( IAXX + K - 1 ) = ABS( XM( IAB4 + JJ - 1 ) )
   17    CONTINUE
   18    CONTINUE
         CALL TRIAGE(M(IAXX),M(IANUME),NIMPR1,NOE,M(IANUMS),M(IANSAV))
         DO 19 NN=1,NIMPR1
            NUM = M(IANUMS + NN - 1)
            NUDL = 1
            IAB41 = IAB4 + NDSM * ND * ( NUM - 1 ) + I - 1
            IF ( ILANG .EQ. 1 ) THEN
               WRITE (IMPRIM,230) NUM,NUDL,XM(IAB41)
            ELSE
               WRITE (IMPRIM,130) NUM,NUDL,XM(IAB41)
            END IF
            IF (ND .EQ. 1) GO TO 19
            IF ( ILANG .EQ. 1 ) THEN
             WRITE (IMPRIM,240) (NUDL,XM(IAB41+NDSM*(NUDL-1)),NUDL=2,ND)
            ELSE
             WRITE (IMPRIM,140) (NUDL,XM(IAB41+NDSM*(NUDL-1)),NUDL=2,ND)
            END IF
   19    CONTINUE
   20 CONTINUE
   22 CONTINUE
      IF ( KPAGE .NE. NPAGE ) GO TO 1
      END IF
C
      CALL TUER('XTAX',M)
      CALL TUER('NUME',M)
      IF ( IMPRE .NE. 0 ) THEN
         IF ( ILANG .EQ. 1 ) THEN
            WRITE (IMPRIM,250)
         ELSE
            WRITE (IMPRIM,150)
         END IF
      END IF
      RETURN
C     ------  CAS NON PRIS EN COMPTE   ------
   21 CONTINUE
      IF ( ILANG .EQ. 1 ) THEN
         WRITE (IMPRIM,210)
      ELSE
         WRITE (IMPRIM,110)
      END IF
      STOP
      END
