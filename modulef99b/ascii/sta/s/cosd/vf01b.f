         SUBROUTINE VF01B(NDIM,M,XXX)
C -------------------------
C          VF01B
C -------------------------------------
C
         DIMENSION XXX(*),FFCO(8)
         COMMON/BHAR/XX,YY,ZZ,NFR
         COMMON/VF01C/F,IWW(5)
         COMMON/VF01D/G(3)
         COMMON/VF01E/C(10)
         COMMON/VF01F/GC(4,10)
           X=XXX(1)
           Y=XXX(2)
           Z=XXX(3)
C
          F=(X-XX)*(X-XX)+(Y-YY)*(Y-YY)+(Z-ZZ)*(Z-ZZ)
          CALL CALFC(NFR,X,Y,Z,FFCO)
          C(1)=FFCO(1)
          C(2)=FFCO(2)
          G(1)=2*(X-XX)
          G(2)=2*(Y-YY)
          G(3)=2*(Z-ZZ)
          GC(1,1)=FFCO(3)
          GC(1,2)=FFCO(4)
          GC(2,1)=FFCO(5)
          GC(2,2)=FFCO(6)
          GC(3,1)=FFCO(7)
          GC(3,2)=FFCO(8)
          END
