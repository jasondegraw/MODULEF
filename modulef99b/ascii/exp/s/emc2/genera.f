      integer function genera(act)
      integer act
c
      save
c
c     actions d'interet general (menu 3) ( a gauche)
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c
      external cnstr2,appli2,appli3,anal3,anal5,anal6
      integer  cnstr2,appli2,appli3,anal3,anal5,anal6
c-old      external anal3,constr,lireg3
c-old      integer  anal3,constr,lireg3
c-oldc      external      appli1,lireg4
c-oldc      integer       appli1,lireg4
c-old      external      appli2,lireg5
c-old      integer       appli2,lireg5
c-old      external      appli3,lireg6
c-old      integer       appli3,lireg6
      integer  rfsomm,rfaret
      external rfsomm,rfaret
c
c       integer pile(64),debutg,sizpil,ppile
       integer i,nfbd,io,k,numn,err,pt,pt1
       integer at(4:6),aa(4:6)
       logical bool,bool1
c      cases marquees
       integer mkcas1,mkcas2
       integer fin,inter,det,sauv,rest,raz,hard,soft,sh,trac,intrp
       integer cnst,mail,mesh
       parameter(fin=1
     +          ,inter=2
     +          ,det=3
     +          ,sauv=4
     +          ,rest=5
     +          ,raz=6
     +          ,hard=7
     +          ,soft=8
     +          ,sh=9
     +          ,trac=10
     +          ,intrp=11
     +          ,cnst=12
     +          ,mail=13
     +          ,mesh=14)
       character*256 buf
       character namebd*80
 
       logical ffac
c
       genera=0
       if(act.eq.0)then
c        action vide
         return
       elseif(act.lt.0)then
         print*,'initialisation de genera'
c-old         ppile=1
c-old         pile(ppile)=1
c-old         debutg=1
c-old         sizpil=64
         mkcas1=raz
         mkcas2=cnst
         numn=3
         call menumk(numn,mkcas2,vmark)
c        declenchement de la trace sur le fichier trace
         call itrace(faux,numn,trac,mkcas1,mkcas2)
         call inqfac(ffac)
         if(appli.eq.const)then
           i=anal3(cnstr2,0)
c         elseif(appli.eq.apli1)then
c           i=anal3(appli1,0)
         elseif(appli.eq.apli2)then
           i=anal5(appli2,0)
         elseif(appli.eq.apli3)then
           i=anal6(appli3,0)
         else
           call scrtch(' genera appel application inconnue!...')
           print*,' genera appel application inconnue!...',appli
           call tilt
         endif
         return
       elseif(act.eq.999)then
c        action speciale d'appel du niveau superieur (3)
         if(appli.eq.const)then
           i=anal3(cnstr2,vlmenu)
c         elseif(appli.eq.apli1)then
c           i=anal4(appli1,vlmenu)
         elseif(appli.eq.apli2)then
           i=anal5(appli2,vlmenu)
         elseif(appli.eq.apli3)then
           i=anal6(appli3,vlmenu)
c-old         if(appli.eq.const)then
c-old           i=anal3(pile,debutg,constr,sizpil,ppile,lireg3,vlmenu)
c-old         elseif(appli.eq.apli1)then
c-oldc           i=anal3(pile,debutg,appli1,sizpil,ppile,lireg4,vlmenu)
c-old         elseif(appli.eq.apli2)then
c-old           i=anal3(pile,debutg,appli2,sizpil,ppile,lireg5,vlmenu)
c-old         elseif(appli.eq.apli3)then
c-old           i=anal3(pile,debutg,appli3,sizpil,ppile,lireg6,vlmenu)
        else
           call scrtch(' genera appel application inconnue!...')
           print*,' genera appel application inconnue!...',appli
           call tilt
         endif
         return
       endif
 
c       print*,'genera, action numero:',act
       goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20),act
       call scrtch('genera:ERREUR system,action erronnee')
       print*,'ERREUR:genera,action erronnee',act
       return
 
1      continue
c        finir
         if(ptintr.ne.0)then
           close (interp(ptintr))
           ptintr=ptintr-1
           if(ptintr.eq.0)then
c            demarquage de la case interprete
             call menumk(3,11,unmark)
           endif
c          demarquage de la case finir
           call menumk(3,1,unmark)
           return
         endif
         if(trace.ne.0)then
           close (trace)
           trace=0
         endif
         call enddev(devic)
         stop 'fin normale de emc2.......'
 
2      continue
c        detruire   ( pas autoriser en appli2)
         if(appli.eq.apli2.or.appli.eq.apli3)then
            call scrtch('on ne peut rien detruire'                      #FR
     +          //     ' en maillage ou ed_mesh')                       #FR
C          call scrtch('It impossible to remove some thing'             #GB
C    +          //     ' in  mesh ou ed_mesh appli.')                   #GB



           return
         elseif(vlmenu.eq.coord.or.adr.eq.nil)then
           call scrtch('on ne peut plus detruire ce type de data')
           return
         endif
c        si c'est un point , on verifie s'il appartient a une spline
         if(bd(0,adr).eq.point)then
           do 200 i=1,ptbd
             if(bd(0,i).eq.spline)then
               pt1=bd(2,i)
               pt=removv(adr,pt1)
               if(length(pt).lt.length(pt1))then
c                le point appartenait a cette spline, on efface la splin
                 call drawad(i,-1)
                 call freel(pt1)
                 bd(1,i)=length(pt)
                 bd(2,i)=pt
                 if(bd(1,i).ge.2)then
c                  on trace la spline
                   call drawad(i,0)
                 else
c                  on detruit la spline
                   call freel(pt)
                   bd(0,i)=vide
                 endif
               else
c                le point n'appartenait pas a la spline
                 call freel(pt)
               endif
             endif
200        continue
         endif
c        retrace en couleur du fond l'objet d'adresse adr dans la bd
         call drawad(adr,-1)
c        detruit l'objet d'adresse adr dans la bd
         if(bd(0,adr).eq.spline)then
c          cas particulier des splines on libere la liste, mais on ne de
c          pas les points
           pt1=bd(2,adr)
           call freel(pt1)
         endif
         bd(0,adr)=vide
         nbnode(adr)=2
         raison(adr)=1.
         nuref(gauche,adr) =0
         nuref1(gauche,adr) =0
         nuref2(gauche,adr) =0
         nuref(droit,adr) =0
         nuref1(droit,adr) =0
         nuref2(droit,adr) =0
         return
 
3      continue
c        interroger    
c        dump de l'objet d'adresse adr ou x,y
         buf = '--ERREUR--'
         if(vlmenu.eq.sommet)then
           write(buf,'(a,i10,2(a,1pe12.5),a,2(i10,a),0pf6.4)')
     +           'sommet:',adrsom
     +          ,';x =',cr(1,adrsom),';y =',cr(2,adrsom)
     +          ,';ref=',rfsomm(adrsom)
     +          ,';sommet_origne=',nsorig(adrsom)
     +          ,';abscisse=',abcurv(adrsom)
         elseif(vlmenu.eq.arete)then
           write(buf,'(5(a,i10))')
     +      'arete:'          ,adrare
     +     ,';de_sommets='    ,nsea(adrare-3,adrtri)
     +     ,';'               ,nsea(mod(adrare-3,3)+1,adrtri)
     +     ,';du_triangle='   ,adrtri
     +     ,';de_reference:'  ,rfaret(adrtri,adrare)
 
         elseif(vlmenu.eq.triang)then
            do 3010 i=4,6
              if(nsea(i,adrtri).gt.0) then
                aa(i)=mod(nsea(i,adrtri),8)
                at(i)=nsea(i,adrtri)/8
              else
                at(i)=nsea(i,adrtri)
                aa(i)=0
              endif
3010        continue
            write(buf,'(a,i5,3(a,3(i5,a)),a,i5,a,i5)')
     +        'triangle:',adrtri
     +      , ';de_sommets:'      ,  (nsea(i,adrtri) , ';' ,i=1,3)
     +      , ';element_adjacent:',  (at(i)          , ';' ,i=4,6)
     +      , ';au_arete:'        ,  (aa(i)          , ';' ,i=4,6)
     +      , ';ref_ssd:',refsd(adrssd),';ssd:',adrssd
         elseif(vlmenu.eq.sousdo)then
             write(buf,'(a,i10,a,i10)') 'numero_sous_domaine=',adrssd
     +                      ,';reference_sous_domaine=',refsd(adrssd)
         elseif(vlmenu.eq.coord)then
           write(buf,9991)x,y
         elseif(vlmenu.eq.nu)then
           write(buf,9990)numer
9990       format('valeur=',g11.4)
         elseif(adr.eq.nil) then
         elseif(bd(0,adr).eq.point)then
           write(buf,9991)bd(1,adr),bd(2,adr)
     +          ,nuref(gauche,adr),nuref1(gauche,adr),nuref2(gauche,adr)
9991       format('point:x=',g10.4,';y=',g10.4
     +          ,';nuref=',i3,';nuref1=',i3,';nuref2=',i3)
         elseif(bd(0,adr).gt.point)then
           write(buf,9992)bd(1,adr),bd(2,adr),bd(0,adr)
9992       format('cercle:centre:x=',g10.4,';y=',g10.4,';rayon=',g10.4)
         elseif(bd(0,adr).eq.droite)then
           write(buf,9993)bd(1,adr),bd(2,adr),bd(3,adr)
9993       format(sp,'droite:',g11.4,'*x',g11.4
     +           ,'*y',g11.4,'= 0')
         elseif(bd(0,adr).eq.arc)then
           if(appli.eq.const)then
c            constr
             if( fissur(adr))then
c              fissure
             write(buf,9994)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +                   ,bd(5,adr)*180./pi
     +          ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +          ,nuref(gauche,adr),nuref(droit,adr)
     +          ,nuref1(gauche,adr),nuref1(droit,adr)
     +          ,nuref2(gauche,adr),nuref2(droit,adr)
     +          ,nbnode(adr)-1,raison(adr)
             else
c              pas fissure
             write(buf,9998)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +                   ,bd(5,adr)*180./pi
     +          ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +          ,nuref(gauche,adr),nuref1(gauche,adr),nuref2(gauche,adr)
     +          ,nbnode(adr)-1,raison(adr)
             endif
           elseif(appli.eq.apli2)then
c            appli2
             if(fissur(adr))then
c              fissure
             write(buf,9994)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +                   ,bd(5,adr)*180./pi
     +          ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +          ,nuref(gauche,adr),nuref(droit,adr)
     +          ,nuref1(gauche,adr)
     +          ,nuref1(droit,adr)
     +          ,nuref2(gauche,adr)
     +          ,nuref2(droit,adr)
     +          ,nbnode(adr)-1,raison(adr)
             else
c              pas fissure
             write(buf,9998)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +                   ,bd(5,adr)*180./pi
     +          ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +          ,nuref(gauche,adr),nuref1(gauche,adr)
     +          ,nuref2(gauche,adr)
     +          ,nbnode(adr)-1,raison(adr)
             endif
           elseif(appli.eq.apli3)then
c            appli3
             if(fissur(adr))then
c              fissure
             write(buf,9994)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +                   ,bd(5,adr)*180./pi
     +          ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +          ,nuref(gauche,adr),nuref(droit,adr)
     +          ,nuref(gauche,nuref1(gauche,adr))
     +          ,nuref(gauche,nuref1(droit,adr))
     +          ,nuref(gauche,nuref2(gauche,adr))
     +          ,nuref(gauche,nuref2(droit,adr))
     +          ,nbnode(adr)-1,raison(adr)
             else
c              pas fissure
             write(buf,9998)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +                   ,bd(5,adr)*180./pi
     +          ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +          ,nuref(gauche,adr)
     +          ,nuref(gauche,nuref1(gauche,adr))
     +          ,nuref(gauche,nuref2(gauche,adr))
     +          ,nbnode(adr)-1,raison(adr)
             endif
           endif
9994       format('arc_fissure:xc=',g10.4,';yc=',g10.4
     +          ,';x1=',g10.4,';y1=',g10.4,';a=',f6.1
     +          ,'dgs;r=',g10.4
     +          ,';rfg=',i3,';rfd=',i3,';rf1g=',i3
     +          ,';rf1d=',i3,';rf2g=',i3,';rf2d=',i3
     +          ,';interv=',i3,';rais=',f4.2)
9998       format('arc:xc=',g10.4,';yc=',g10.4
     +          ,';x1=',g10.4,';y1=',g10.4,';a=',f6.1
     +          ,'dgrs;r=',g10.4
     +          ,';nuref=',i3,';nuref1=',i3,';nuref2=',i3
     +          ,';nb_intervals=',i3,';raison=',f4.2)
         elseif(bd(0,adr).eq.segmen)then
           if(appli.eq.const)then
c            constr
             if(fissur(adr))then
c              fissure
             write(buf,9995)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +       ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +       ,nuref(gauche,adr),nuref(droit,adr)
     +       ,nuref1(gauche,adr),nuref1(droit,adr)
     +       ,nuref2(gauche,adr),nuref2(droit,adr)
     +       ,nbnode(adr)-1,raison(adr)
             else
c              pas fissure
             write(buf,9999)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +       ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +       ,nuref(gauche,adr),nuref1(gauche,adr),nuref2(gauche,adr)
     +       ,nbnode(adr)-1,raison(adr)
             endif
           elseif(appli.eq.apli2)then
c            appli2
             if(fissur(adr))then
c              fissure
               write(buf,9995)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +         ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +         ,nuref(gauche,adr),nuref(droit,adr)
     +         ,nuref1(gauche,adr)
     +         ,nuref1(droit,adr)
     +         ,nuref2(gauche,adr)
     +         ,nuref2(droit,adr)
     +         ,nbnode(adr)-1,raison(adr)
             else
c              pas fissure
               write(buf,9999)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +         ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +         ,nuref(gauche,adr),nuref1(gauche,adr)
     +         ,nuref2(gauche,adr)
     +         ,nbnode(adr)-1,raison(adr)
             endif
           elseif(appli.eq.apli3)then
c            appli3
             if(fissur(adr))then
c              fissure
               write(buf,9995)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +         ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +         ,nuref(gauche,adr),nuref(droit,adr)
     +         ,nuref(gauche,nuref1(gauche,adr))
     +         ,nuref(gauche,nuref1(droit,adr))
     +         ,nuref(gauche,nuref2(gauche,adr))
     +         ,nuref(gauche,nuref2(droit,adr))
     +         ,nbnode(adr)-1,raison(adr)
             else
c              pas fissure
               write(buf,9999)bd(1,adr),bd(2,adr),bd(3,adr),bd(4,adr)
     +         ,sqrt((bd(1,adr)-bd(3,adr))**2+(bd(2,adr)-bd(4,adr))**2)
     +         ,nuref(gauche,adr)
     +         ,nuref(gauche,nuref1(gauche,adr))
     +         ,nuref(gauche,nuref2(gauche,adr))
     +         ,nbnode(adr)-1,raison(adr)
             endif
           endif
9995       format('segment_fissure:x1=',g10.4,';y1=',g10.4
     +          ,';x2=',g10.4,';y2=',g10.4
     +          ,';l=',g10.4
     +          ,';rf_g=',i3,';rf_d=',i3,';rf1_g=',i3
     +          ,';rf1_d=',i3,';rf2_g=',i3,';rf2_d=',i3
     +          ,';intervals=',i3,';raison=',f4.2)
9999       format('segment:x1=',g10.4,';y1=',g10.4
     +          ,';x2=',g10.4,';y2=',g10.4
     +          ,';l=',g10.4
     +          ,';nuref=',i3,';nuref1=',i3,';nuref2=',i3
     +          ,';nb_intervals=',i3,';raison=',f4.2)
         elseif(bd(0,adr).eq.spline)then
c          teste si elle fermee
           pt=bd(2,adr)
           pt1=car(pt)
3000       continue
           if(cdr(pt).ne.nil)then
             pt=cdr(pt)
             goto 3000
           endif
           pt=car(pt)
           if(appli.eq.const)then
c            constr
             if(sqrt((bd(1,pt1)-bd(1,pt))**2+(bd(2,pt1)-bd(2,pt))**2)
     +         .ge.eps)then
               if(fissur(adr))then
c                fissure
                 write(buf,9996)int(bd(1,adr))
     +           ,nuref(gauche,adr),nuref(droit,adr)
     +           ,nuref1(gauche,adr),nuref1(droit,adr)
     +           ,nuref2(gauche,adr),nuref2(droit,adr)
     +           ,nbnode(adr)-1,raison(adr)
               else
c                pas fissure
                 write(buf,3996)int(bd(1,adr))
     +           ,nuref(gauche,adr),nuref1(gauche,adr)
     +           ,nuref2(gauche,adr)
     +           ,nbnode(adr)-1,raison(adr)
               endif
             else
               if(fissur(adr))then
c                fissure
                 write(buf,9997)int(bd(1,adr))
     +           ,nuref(gauche,adr),nuref(droit,adr)
     +           ,nuref1(gauche,adr),nuref1(droit,adr)
     +           ,nuref2(gauche,adr),nuref2(droit,adr)
     +           ,nbnode(adr)-1,raison(adr)
               else
c                pas fissure
                 write(buf,3997)int(bd(1,adr))
     +          ,nuref(gauche,adr),nuref1(gauche,adr),nuref2(gauche,adr)
     +          ,nbnode(adr)-1,raison(adr)
               endif
             endif
           elseif(appli.eq.apli2)then
c            appli2
             if(sqrt((bd(1,pt1)-bd(1,pt))**2+(bd(2,pt1)-bd(2,pt))**2)
     +         .ge.eps)then
               if(fissur(adr))then
c                fissure
                 write(buf,9996)int(bd(1,adr))
     +          ,nuref(gauche,adr),nuref(droit,adr)
     +          ,nuref1(gauche,adr)
     +          ,nuref1(droit,adr)
     +          ,nuref2(gauche,adr)
     +          ,nuref2(droit,adr)
     +          ,nbnode(adr)-1,raison(adr)
               else
c                pas fissure
                 write(buf,3996)int(bd(1,adr))
     +          ,nuref(gauche,adr),nuref1(gauche,adr)
     +          ,nuref2(gauche,adr)
     +          ,nbnode(adr)-1,raison(adr)
               endif
             else
               if(fissur(adr))then
c                fissure
                 write(buf,9997)int(bd(1,adr))
     +          ,nuref(gauche,adr),nuref(droit,adr)
     +          ,nuref1(gauche,adr)
     +          ,nuref1(droit,adr)
     +          ,nuref2(gauche,adr)
     +          ,nuref2(droit,adr)
     +          ,nbnode(adr)-1,raison(adr)
               else
c                pas fissure
                 write(buf,3997)int(bd(1,adr))
     +          ,nuref(gauche,adr),nuref1(gauche,adr)
     +          ,nuref2(gauche,adr)
     +          ,nbnode(adr)-1,raison(adr)
               endif
             endif
           elseif(appli.eq.apli3)then
c            appli3
             if(sqrt((bd(1,pt1)-bd(1,pt))**2+(bd(2,pt1)-bd(2,pt))**2)
     +         .ge.eps)then
               if(fissur(adr))then
c                fissure
                 write(buf,9996)int(bd(1,adr))
     +          ,nuref(gauche,adr),nuref(droit,adr)
     +          ,nuref(gauche,nuref1(gauche,adr))
     +          ,nuref(gauche,nuref1(droit,adr))
     +          ,nuref(gauche,nuref2(gauche,adr))
     +          ,nuref(gauche,nuref2(droit,adr))
     +          ,nbnode(adr)-1,raison(adr)
               else
c                pas fissure
                 write(buf,3996)int(bd(1,adr))
     +          ,nuref(gauche,adr)
     +          ,nuref(gauche,nuref1(gauche,adr))
     +          ,nuref(gauche,nuref2(gauche,adr))
     +          ,nbnode(adr)-1,raison(adr)
               endif
             else
               if(fissur(adr))then
c                fissure
                 write(buf,9997)int(bd(1,adr))
     +          ,nuref(gauche,adr),nuref(droit,adr)
     +          ,nuref(gauche,nuref1(gauche,adr))
     +          ,nuref(gauche,nuref1(droit,adr))
     +          ,nuref(gauche,nuref2(gauche,adr))
     +          ,nuref(gauche,nuref2(droit,adr))
     +          ,nbnode(adr)-1,raison(adr)
               else
c                pas fissure
                 write(buf,3997)int(bd(1,adr))
     +          ,nuref(gauche,adr)
     +          ,nuref(gauche,nuref1(gauche,adr))
     +          ,nuref(gauche,nuref2(gauche,adr))
     +          ,nbnode(adr)-1,raison(adr)
               endif
             endif
           endif
 9996      format('spline_fissure:nombre_de_sommets=',i3                #FR
     +      ,';nuref_g=',i3,';nuref_d=',i3,';nuref1_g=',i3              #FR
     +      ,';nuref1_d=',i3,';nuref2_g=',i3,';nuref2_d=',i3            #FR
     +      ,';nb_intervals=',i3,';raison=',f4.2)                       #FR
 3996      format('spline:nombre_de_sommets=',i3                        #FR
     +      ,';nuref=',i3,';nuref1=',i3,';nuref2=',i3                   #FR
     +      ,';nb_intervals=',i3,';raison=',f4.2)                       #FR
 9997      format('spline_fermee_fissure:nombre_de_sommets=',i3         #FR
     +      ,';nuref_g=',i3,';nuref_d=',i3,';nuref1_g=',i3              #FR
     +      ,';nuref1_d=',i3,';nuref2_g=',i3,';nuref2_d=',i3            #FR
     +      ,';nb_intervals=',i3,';raison=',f4.2)                       #FR
 3997      format('spline_fermee:nombre_de_sommets=',i3                 #FR
     +      ,';nuref=',i3,';nuref1=',i3,';nuref2=',i3                   #FR
     +      ,';nb_intervals=',i3,';raison=',f4.2)                       #FR
C9996      format('spline_fissure:number_of_vertices=',i3               #GB
C    +      ,';nuref_g=',i3,';nuref_d=',i3,';nuref1_g=',i3              #GB
C    +      ,';nuref1_d=',i3,';nuref2_g=',i3,';nuref2_d=',i3            #GB
C    +      ,';nb_intervals=',i3,';ratio=',f4.2)                        #GB
C3996      format('spline:number_of_vertices=',i3                       #GB
C    +      ,';nuref=',i3,';nuref1=',i3,';nuref2=',i3                   #GB
C    +      ,';nb_intervals=',i3,';ratio=',f4.2)                        #GB
C9997      format('spline_close_fissure:number_of_vertices=',i3         #GB
C    +      ,';nuref_g=',i3,';nuref_d=',i3,';nuref1_g=',i3              #GB
C    +      ,';nuref1_d=',i3,';nuref2_g=',i3,';nuref2_d=',i3            #GB
C    +      ,';nb_intervals=',i3,';ratio=',f4.2)                        #GB
C3997      format('spline_close:number_of_vertices=',i3                 #GB
C    +      ,';nuref=',i3,';nuref1=',i3,';nuref2=',i3                   #GB
C    +      ,';nb_intervals=',i3,';ratio=',f4.2)                        #GB
         endif
         call cprim(buf, i)
         call scrtch(buf)
         return
 
4      continue
c        sauver bd
       if(appli.ne.apli3)then
c        cas de constr et maillage
          call intext('donner le nom de votre bd en save:',80,namebd,i) #FR
C         call intext('give the name of DB file for saving:'            #GB
C    +               ,80,namebd,i)                                      #GB
         if(i.eq.0)return
         inquire (file=namebd(1:i)//exbd,exist=bool,opened=bool1)
         if(bool1.and.bool)then
           call scrtch('le fichier est deja ouvert. changer de nom')
           goto 4
         endif
         if(bool)then
           call scrtch('le fichier existe deja on cree un _bak')
c           call exec('dlf ' // namebd(1:i) // exbdbk)
c           call exec('chn ' // namebd(1:i) // exbd // ' '
c     +                      // namebd(1:i) // exbdbk )
           
           if(fouvri(nfbd,namebd(1:i)//exbd,' ',0).ne.0)then
           call scrtch('pb dans open de votre fichier, changer de nom!')
             goto 4
           endif
           if(fouvri(io,namebd(1:i)//exbdbk,' ',0).ne.0)then
           call scrtch('pb dans open de votre fichier, changer de nom!')
             close (nfbd)
             goto 4
           endif
555        continue
           buf=' '
           read(nfbd,'(a)',end=666)buf
           do k=255,1,-1
             if(buf(k:k).ne.' ')goto 777
           enddo
777        continue
           write(io,'(a)')buf(1:k)
           goto 555
666        continue
           close (nfbd)
           close (io)
         endif
         if(fouvri(nfbd,namebd(1:i)//exbd,' ',0).ne.0)then
           call scrtch('pb dans open de votre fichier, changer de nom!')
           goto 4
         endif
c        sauvbd tient en compte appli2
         call sauvbd(nfbd)
         close (nfbd)
       else
c        cas de ed_mesh
         call ecrmsh
         write (buf,2299) nbs,nbtria,nbquad,nbsd,nba
         call scrtch(buf)
 2299  format('nb de sommets =',i6,'; nb de triangles =',i6             #FR  
     +        ,'; nb de quadrangles =',i6                               #FR
     +        ,'; nb de sous domaines =',i4,'; nb d''aretes =',i5)      #FR
C2299  format('nb of vertices =',i6,'; nb of triangles =',i6            #GB  
C    +        ,'; nb of quadrangles =',i6                               #GB
C    +        ,'; nb of subdomaines =',i4,'; nb of edges=',i5)          #GB
       endif
         return
 
5      continue
c        restaurer bd
       if(appli.ne.apli3)then
c        cas de constr et maillage
          call intext('donner le nom de votre bd:',80,namebd,i)         #FR
C         call intext('give the name of bd file:',80,namebd,i)          #GB
         if(i.eq.0)return
         if(fouvri(nfbd,namebd(1:i)//exbd,'old',0).ne.0)then
           call scrtch('pb dans open de votre fichier, changer de nom.'
     +                // namebd(1:i)//exbd)
           goto 5
         endif
c        restbd tient en compte appli2
         call restbd(nfbd)
         close (nfbd)
       else
c        cas de ed_mesh
c        add mesh
         call addmsh
       endif
         if(.not.ffac)then
c          tektro ou device sans effacement selectif
           call clean
c          affichage des menus et des differents cadres
           call afmenu(0)
c          affichage de la zone reservee
           call afcalc
         else
           call noirci(fentre)
         endif
         call afetat
         call affich
c        calcul de la boite de travail et du eps
         call qboite
         return
 
6      continue
         return
 
7      continue
c        application construction
         if(appli.eq.const) then
           return
         elseif(appli.eq.apli2)then
c          conversion en bd standart
           call bd2bd
c          restauration du menu de designation
         elseif(appli.eq.apli3)then
c          conversion en bd standart
           call bd3bd
c          restauration du menu de designation
         endif
c-old         appli=const
c-old         do 701 i=4,mxmenu-2
c-old           acmenu(i)=.false.
c-old701      continue
c-old         acmenu(4)=.true.
c-old         call noirci(fmenu(1,4))
c-old         call demkmn(4)
c-old         call afmenu(4)
c-old         calcu=0
c-old         ppile=1
c-old         pile(ppile)=1
c-old         debutg=1
         i=anal3(cnstr2,0)
         call scrtch('application construction')
         return
 
8      continue
         return
 
9      continue
c        application appli2
         if(appli.eq.apli2)then
           return
         elseif(appli.eq.const) then
           call bdbd2
         elseif(appli.eq.apli3)then
           call bd3bd2
         endif
c-old         appli=apli2
c-old         do 901 i=4,mxmenu-2
c-old           acmenu(i)=.false.
c-old901      continue
c-old         acmenu(6)=.true.
c-old         call noirci(fmenu(1,6))
c-old         call demkmn(6)
c-old         call afmenu(6)
c-old         calcu=0
c-old         ppile=1
c-old         pile(ppile)=1
c-old         debutg=1
c-old         call scrtch('application maillage')
         i=anal5(appli2,0)
         return
 
10     continue
c        application appli3
         if(appli.eq.apli3) then
           return
         elseif(appli.eq.const) then
c          conversion en bd appli2
           call bdbd2
         endif
c        puis conversion en bd appli3
         call bd2bd3 (err)
         if(err.ne.0) then
           call scrtch(' ERROR generation mshptg => appli2')
           call menumk(numn,mkcas2,unmark)
           nucase=mail
           mkcas2=nucase
           call menumk(numn,mkcas2,vmark)
          goto 9
         endif
c-old         appli=apli3
c-old         do 1001 i=4,mxmenu-2
c-old           acmenu(i)=.false.
c-old1001      continue
c-old         acmenu(7)=.true.
c-oldc      print*,'gene:fmenu7=',fmenu(1,7),fmenu(2,7),fmenu(3,7),fmenu
c-old         call noirci(fmenu(1,7))
c-old         call demkmn(7)
c-old         call afmenu(7)
c-old         calcu=0
c-old         ppile=1
c-old         pile(ppile)=1
c-old         debutg=1
c-old         write (buf,2299) nbs,nbtria,nbquad,nbsd,nba
c-old         call scrtch(buf)
         i=anal6(appli3,0)
         return
 
11     continue
c        raz_bd
          call razbd
          if(.not.ffac)then
c           tektro ou device sans effacement selectif
            call clean
c           affichage des menus et des differents cadres
            call afmenu(0)
c           affichage de la zone reservee
            call afcalc
            call afetat
          else
           call noirci(fentre)
          endif
          call affich
          return
 
12     continue
c        hard_copy de l'ecran
         call hardcp(0,0)
         return
 
13       continue
c        soft_copy de l'ecran
         call softcp
         return
 
14        continue
c         exec d'une commande shell
C          call intext('entrez votre commande shell: ',100,buf,i)       #GB
           call intext('enter the shell command: ',100,buf,i)           #FR
          if(i.ne.0)then
            buf(i+1:)=' '
            call exec(buf)
          endif
          return
 
15       continue
c        trace
         call itrace(vrais,numn,trac,mkcas1,mkcas2)
         return
 
16       continue
c        interprete
         if(ptintr.ge.mxintr)then
           call scrtch('trops d''imbrications en interpretation')
           return
         endif
          call intext('nom du fichier a interpreter?',100,buf,i)        #FR
C         call intext('name file of LogFile to rerun??',100,buf,i)      #GB
         if(i.ne.0)then
           if(fouvri(interp(ptintr+1),buf(1:i)//extrac,'old',0).ne.0)
     +        goto 16
           ptintr=ptintr+1
         else
           call menumk(numn,mkcas1,unmark)
         endif
         return
 
17       continue
c        mark1
         mkcas1=nucase
         call menumk(numn,mkcas1,vmark)
         return
 
18       continue
c        umark1
         call menumk(numn,mkcas1,unmark)
         return
 
19       continue
c        mark2
         mkcas2=nucase
         call menumk(numn,mkcas2,vmark)
         return
 
20       continue
c        umark2
         call menumk(numn,mkcas2,unmark)
         return
 
 
 
 
c-----------------------------------------------------------------------
c                     fin niveau 2   menus generaux
c-----------------------------------------------------------------------
       end
