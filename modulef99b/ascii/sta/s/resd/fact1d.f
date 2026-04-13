      SUBROUTINE FACT1D(MU,A,B,NTDL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C      SP FACT1D
C      ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : A PARTIR DE A = L * TL FORMATION DE L(-1) * B * L(-T)
C ----- CE SP EST APPELE PAR FACTOR : ICI VERSION DOUBLE PRECISION
C
C PARAMETRES D'ENTREE
C -------------------
C MU    TABLEAU POINTEUR SUR LE PROFIL DE LA MATRICE A
C A     MATRICE PROFIL TRIANGULAIRE SUPERIEURE FACTORISEE(=L)
C B     MATRICE SYMETRIQUE STOCKEE SOUS FORME TRIANGULAIRE SUPERIEURE
C NTDL  NOMBRE TOTAL DE DL DU MAILLAGE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C ......................................................................
      DOUBLE PRECISION SA,A,B
      DIMENSION A(*),B(*),MU(*)
C
      IF(MU(2) .NE. 1) GOTO 1000
C
C     A EST NON DIAGONALE
C     -------------------
C
      IB0=0
      JA=1
      DO 1 JP=1,NTDL
      IAU=MU(JP+1)-MU(JP)-1
      JMI=JP-IAU
      JA0=JA
      IB=IB0+JMI
              DO 21 NC=JP,NTDL
              SA=0.D0
              JA=JA0
              IF(IAU) 4,4,5
    5              DO 3 NPD=1,IAU
                   SA=SA+A(JA)*B(IB)
                   JA=JA+1
                   IB=IB+1
    3              CONTINUE
    4         B(IB)=(B(IB)-SA)/A(JA)
              IB=IB+NC-IAU
   21         CONTINUE
      JA=JA+1
      IB0=IB0+JP
    1 CONTINUE
C
      JA=1
      IB=0
      DO 10 JP=1,NTDL
      IAU=MU(JP+1)-MU(JP)-1
      JMI=JP-IAU
      JA0=JA
              DO 13 NC=1,JP
              IB=IB+1
              SA=0.D0
              JA=JA0
              IF(IAU) 14,14,15
   15         NPD1=NC-JMI
              IF(NPD1) 16,16,17
   17         IB0=NC*(NC-1)/2+JMI
                   DO 18 NPD=1,NPD1
                   SA=SA+A(JA)*B(IB0)
                   JA=JA+1
                   IB0=IB0+1
   18              CONTINUE
               NPD1=JP-NC
               IF(NPD1) 14,14,26
   16         NPD1=IAU
              IB0=(JP-NPD1)*(JP-NPD1-1)/2+NC
   26         CONTINUE
                   DO 19 NPD=1,NPD1
                   SA=SA+A(JA)*B(IB0)
                   IB0=IB0+JP-NPD1+NPD-1
                   JA=JA+1
   19              CONTINUE
   14         B(IB)=(B(IB)-SA)/A(JA)
   13         CONTINUE
      JA=JA+1
   10 CONTINUE
      GOTO 2000
C
C     A EST DIAGONALE
C     ---------------
C
 1000 NC=0
            DO 1001 JA=1,NTDL
                 DO 1002 IB=1,JA
                 NC=NC+1
                 IF( B(NC) .EQ. 0) GOTO 1002
                 B(NC) = B(NC) / (A(JA) * A(IB))
 1002            CONTINUE
 1001       CONTINUE
C
 2000 RETURN
      END
