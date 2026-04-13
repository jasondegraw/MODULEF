{
   printf("$(mb)/%s : $(ms)/ppal/%s.f ",$1,$1);
   for (k=2 ; k <= NF ; k++ ) {
       if ($k == "$(F3D)") printf(" $(F3D1)")
       else if ($k == "stdl_sun") ;
       else if ($k == "????") ;
       else if ($k == "$(ZZZZ)") printf(" $(ZZZ1)")
       else if ($k == "$(BLAS)") printf(" $(BLAS1)")
       else printf(" $(ml)/lib%s.a",$k)
                              };
   printf("\n");
   printf("	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/%s.f \n",$1);
   printf("	$(LINK) -o $@ $(OBJS) $(CPPFLAGS)");
   for (k=2 ; k <= NF ; k++ ) {
       if ($k == "$(F3D)") printf(" $(F3D2)")
       else if ($k == "????") ;
       else if ($k == "$(ZZZZ)") printf(" $(ZZZ2)")
       else if ($k == "$(BLAS)") printf(" $(BLAS2)")
       else if ($k == "stdl_sun") ;
       else printf(" -l%s",$k)
                              };
   printf(" $(STDLIB) \n",$1);
   printf("	rm -f $(mi)/%s.o \n",$1);
   printf("\n");
}
