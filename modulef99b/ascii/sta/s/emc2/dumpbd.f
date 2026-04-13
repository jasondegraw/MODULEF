      subroutine dumpbd
 
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i,j,pt
      character*1 coteg,coted
 
      print*,'............... dumpbd..................'
      print*,'DUMPBD: ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      do 10 i=1,max(finbd3,finbd,ptbd)
         if(cnx(gauche,i).eq.gauche)then
           coteg='g'
         else
           coteg='d'
         endif
         if(cnx(droit,i).eq.droit)then
           coted='d'
         else
           coted='g'
         endif
         if(bd(0,i).eq.point)then
           print*,'i=',i,'         POINT: x,y',bd(1,i),bd(2,i)
     +       ,' nuref_g =',nuref (gauche,i),' nuref_d =',nuref (droit,i)
     +       ,' nuref1_g=',nuref1(gauche,i),' nuref1_d=',nuref1(droit,i)
     +       ,' nuref2_g=',nuref2(gauche,i),' nuref2_d=',nuref2(droit,i)
           print*,'                    adp1=',adp1(i),' adp2=',adp2(i)
     +        ,'       adjacences:'
           pt=adjabd(i)
1          continue
           if(pt.ne.nil)then
             print*,'                         element',caar(pt)
     +             ,' par l''extremite=',cdar(pt)
             pt=cdr(pt)
             goto 1
           endif
        elseif(bd(0,i).ne.vide)then
          print*,'i=',i,'   bd=',(bd(j,i),j=0,5)
     +          ,' conx_g=',conx(gauche,i),' conx_d=',conx(droit,i)
     +          ,' cnx_g= ',coteg,' cnx_d= ',coted
     +          ,' adp1=',adp1(i),' adp2=',adp2(i)
          print*,'            ..... fissur=',fissur(i),' .....'
     +       ,' nuref_g =',nuref (gauche,i),' nuref_d =',nuref (droit,i)
     +       ,' nuref1_g=',nuref1(gauche,i),' nuref1_d=',nuref1(droit,i)
     +       ,' nuref2_g=',nuref2(gauche,i),' nuref2_d=',nuref2(droit,i)
             if(bd(0,i).eq.spline)then
               print*,'              cette spline reference les points:'
               pt=bd(2,i)
2              continue
               if(pt.ne.nil)then
                 print*,'                                     ',car(pt)
                 pt=cdr(pt)
                 goto 2
               endif
             endif
        endif
10    continue
      return
      end
