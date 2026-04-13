      SUBROUTINE CRMC1C(MUDL,A0,NTDL,EPS,NENTRE,IMPRE,A,NRETOU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT: FACTORISER UNE MATRICE SYMETRIQUE INVERSIBLE SOUS LA
C   ---  FORME  A = L * D * TL  DITE DE CROUT
C        L EST TRIANGULAIRE INFERIEURE A DIAGONALE UNITE
C        D EST DIAGONALE. A0 PUIS D,L SONT STOCKEES SOUS FORME PROFIL
C        C-A-D PAR LIGNES DU 1-ER COEFFICIENT NON NUL AU COEFFICIENT
C        DIAGONAL.
C        A0 ET A=(L,D) EN SORTIE,PEUVENT ETRE CONFONDUES EN ENTREE
C        VERSION COMPLEXE SIMPLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR CRMC1R ( BIBLI RESR )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : TECHSONIC    TEL : 93 74 94 71
C   D'APRES     : A.PERRONNET LAN189 PARIS SEPTEMBRE 1977
C  ...................................................................
      COMPLEX SA,SAU,A,A0,X
      DIMENSION MUDL(*),A0(*),A(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C 100 FORMAT(' **  VERIFY RESULTS  : DIAGONAL COEFFICIENT OF THE DL'    #GB
C    +      ,I6,' IS LOWER THEN EPS (ACURACY)')                         #GB
  100 FORMAT(' ** RESULTATS A VERIFIER : LE COEFFICIENT DIAGONAL DU DL' #F
     +      ,I6,' EST INFERIEUR AU SEUIL DE PRECISION')                 #F
      NRETOU = 0
      IF(MUDL(2) .NE. 1) THEN
C     ------   MATRICE DIAGONALE   ------
         DO 1 IP=1,NTDL
            A(IP) = A0(IP)
            X     = A0(IP)
            IF ( ABS(X) .NE. 0.) GOTO 1
            NRETOU = 1
            IF ( NENTRE .NE. 1 ) RETURN
    1    CONTINUE
      ELSE
C     ------   MATRICE NON DIAGONALE   ------
C        I INDIQUE LES COLONNES IP , J INDIQUE LES LIGNES   JP
         DO 17 JP=1,NTDL
            SA= CMPLX(0.,0.)
            JP1=JP-1
            JA0=MUDL(JP)
            IAU2=MUDL(JP+1)-JA0-1
            JPMI=JP-IAU2
            IF(IAU2) 13,13,2
C           CALCUL DES COEFFICIENTS NON DIAGONAUX
    2          DO 9 IP=JPMI,JP1
                  IA0=MUDL(IP)
                  IAU3=MUDL(IP+1)-IA0-1
                  IPMI=IP-IAU3
                  IF(IPMI-JPMI) 4,3,3
    3               IA=IA0
                    JA=JA0+IPMI-JPMI
                    KP=IPMI
                 GOTO 5
    4               IA=IA0+JPMI-IPMI
                    JA=JA0
                    KP=JPMI
    5           IAU=IP-KP
                SA=CMPLX(0.,0.)
                IF(IAU) 8,8,6
    6              DO 7 KD=1,IAU
                      IAD=MUDL(KP+KD)
                      SA=SA+A(IA+KD)*A(IAD)*A(JA+KD)
    7              CONTINUE
    8              IAU4=IAU+1
                   JA=JA+IAU4
                   A(JA)=(A0(JA)-SA)/A(IA+IAU4)
    9        CONTINUE
C             COEFFICIENT DIAGONAL
   10        SA=CMPLX(0.,0.)
             IF(IAU2) 13,13,11
   11           DO 12 KD=1,IAU2
                   IAD=MUDL(JPMI+KD)
                   SAU=A(JA0+KD)
                   SA=SA+SAU*A(IAD)*SAU
   12           CONTINUE
   13       JA=JA0+IAU2+1
            SAU=A0(JA)-SA
C
            IF(ABS(SAU)-EPS*ABS(A0(JA))) 15,15,16
C           ON EST AU DESSOUS DU SEUIL DE PRECISION
   15       WRITE (IMPRIM,100) JP
            NRETOU=1
            IF ( NENTRE .NE. 1 ) RETURN
   16       A(JA)=SAU
   17    CONTINUE
      END IF
      END
