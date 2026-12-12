-- with Ada.Text_IO;

package body Aoc2026_07 with SPARK_Mode => On is

   -- package IO renames Ada.Text_IO;

   Input : Matrix := [others => [others => 0.0]];

   procedure Initialize_Input;
   procedure Gauss_Jordan;

   procedure Solve is
   begin
      Initialize_Input;
      Gauss_Jordan;
   end Solve;

   function Look_Up (L : Location) return Coordinate;

   function Look_Up_Solution_For_Part1 return Coordinate is
   begin
      return Look_Up (SHOVEL);
   end Look_Up_Solution_For_Part1;

   function Look_Up_Solution_For_Part2 return Coordinate is
   begin
      return Look_Up (X);
   end Look_Up_Solution_For_Part2;

   procedure Gauss_Jordan is
   begin
      for Row in 1 .. 775 loop
         -- Find leading entry.
         declare
            Leading_Entry  : Float;
            Leading_Column : Location;
            Leading_Found  : Boolean := False;
         begin
            for L in Location'Range loop
               if Input (Row, L) /= 0.0 then
                  Leading_Entry  := Input (Row, L);
                  Leading_Column := L;
                  Leading_Found  := True;
                  exit;
               end if;
            end loop;
            -- If there is a leading entry, make it 1.
            if Leading_Found then
               for L in Location'Range loop
                  Input (Row, L) := @ / Leading_Entry;
               end loop;
               -- For all other rows, add/subtract multiple of Row,
               -- so that the column with the leading entry contains 0.
               for Other_Row in 1 .. 775 loop
                  if Other_Row /= Row then
                     declare
                        Factor : constant Float := Input (Other_Row, Leading_Column);
                     begin
                        for L in Location'Range loop
                           Input (Other_Row, L) := @ - Factor * Input (Row, L);
                        end loop;
                     end;
                  end if;
               end loop;
            end if;
         end;
      end loop;
   end Gauss_Jordan;

   function Look_Up (L : Location) return Coordinate is
   begin
      for Row in 1 .. 775 loop
         if Input (Row, L) = 1.0 then
            return (Input (Row, COORD_X), Input (Row, COORD_Y));
         end if;
      end loop;
      -- Should never reach this.
      return (0.0, 0.0);
   end Look_Up;

   procedure Initialize_Input is
   begin
      -- PBJMJN is between DPF and TJJ
      Input (1, PBJMJN) := 2.0;
      Input (1, DPF) := -1.0;
      Input (1, TJJ) := -1.0;
      Input (1, COORD_X) := 0.0;
      Input (1, COORD_Y) := 0.0;
      -- MKQSCM is +168,+408 from FGQDMN
      Input (2, MKQSCM) := 1.0;
      Input (2, FGQDMN) := -1.0;
      Input (2, COORD_X) := +168.0;
      Input (2, COORD_Y) := +408.0;
      -- CNSTV is -125,+211 from WRSHRJ
      Input (3, CNSTV) := 1.0;
      Input (3, WRSHRJ) := -1.0;
      Input (3, COORD_X) := -125.0;
      Input (3, COORD_Y) := +211.0;
      -- MWK is at 15096,18814
      Input (4, MWK) := 1.0;
      Input (4, COORD_X) := 15096.0;
      Input (4, COORD_Y) := 18814.0;
      -- MCJHH is at 17101,18792
      Input (5, MCJHH) := 1.0;
      Input (5, COORD_X) := 17101.0;
      Input (5, COORD_Y) := 18792.0;
      -- DWG is between BJK and VWDGHV
      Input (6, DWG) := 2.0;
      Input (6, BJK) := -1.0;
      Input (6, VWDGHV) := -1.0;
      Input (6, COORD_X) := 0.0;
      Input (6, COORD_Y) := 0.0;
      -- FGTV is +306,+209 from QDFPB
      Input (7, FGTV) := 1.0;
      Input (7, QDFPB) := -1.0;
      Input (7, COORD_X) := +306.0;
      Input (7, COORD_Y) := +209.0;
      -- MQGNH is between BTN and PHHGB
      Input (8, MQGNH) := 2.0;
      Input (8, BTN) := -1.0;
      Input (8, PHHGB) := -1.0;
      Input (8, COORD_X) := 0.0;
      Input (8, COORD_Y) := 0.0;
      -- DCHBPQ is +303,+232 from MWG
      Input (9, DCHBPQ) := 1.0;
      Input (9, MWG) := -1.0;
      Input (9, COORD_X) := +303.0;
      Input (9, COORD_Y) := +232.0;
      -- HWNHM is -36,-7 from KQ
      Input (10, HWNHM) := 1.0;
      Input (10, KQ) := -1.0;
      Input (10, COORD_X) := -36.0;
      Input (10, COORD_Y) := -7.0;
      -- MKRWNP is +188,-125 from QNHKG
      Input (11, MKRWNP) := 1.0;
      Input (11, QNHKG) := -1.0;
      Input (11, COORD_X) := +188.0;
      Input (11, COORD_Y) := -125.0;
      -- RNJRKW is -253,+112 from BMT
      Input (12, RNJRKW) := 1.0;
      Input (12, BMT) := -1.0;
      Input (12, COORD_X) := -253.0;
      Input (12, COORD_Y) := +112.0;
      -- WSHCFK is between HHTCC and HNC
      Input (13, WSHCFK) := 2.0;
      Input (13, HHTCC) := -1.0;
      Input (13, HNC) := -1.0;
      Input (13, COORD_X) := 0.0;
      Input (13, COORD_Y) := 0.0;
      -- PFPFQ is between NP and SMTJMQ
      Input (14, PFPFQ) := 2.0;
      Input (14, NP) := -1.0;
      Input (14, SMTJMQ) := -1.0;
      Input (14, COORD_X) := 0.0;
      Input (14, COORD_Y) := 0.0;
      -- MP is between WRDGKD and HK
      Input (15, MP) := 2.0;
      Input (15, WRDGKD) := -1.0;
      Input (15, HK) := -1.0;
      Input (15, COORD_X) := 0.0;
      Input (15, COORD_Y) := 0.0;
      -- BVDM is between VWRCSG and VQT
      Input (16, BVDM) := 2.0;
      Input (16, VWRCSG) := -1.0;
      Input (16, VQT) := -1.0;
      Input (16, COORD_X) := 0.0;
      Input (16, COORD_Y) := 0.0;
      -- BB is +260,-197 from GPK
      Input (17, BB) := 1.0;
      Input (17, GPK) := -1.0;
      Input (17, COORD_X) := +260.0;
      Input (17, COORD_Y) := -197.0;
      -- KTHR is between SMV and JQQST
      Input (18, KTHR) := 2.0;
      Input (18, SMV) := -1.0;
      Input (18, JQQST) := -1.0;
      Input (18, COORD_X) := 0.0;
      Input (18, COORD_Y) := 0.0;
      -- GQ is +277,+142 from SMTJMQ
      Input (19, GQ) := 1.0;
      Input (19, SMTJMQ) := -1.0;
      Input (19, COORD_X) := +277.0;
      Input (19, COORD_Y) := +142.0;
      -- QVJTS is between J and FKNDD
      Input (20, QVJTS) := 2.0;
      Input (20, J) := -1.0;
      Input (20, FKNDD) := -1.0;
      Input (20, COORD_X) := 0.0;
      Input (20, COORD_Y) := 0.0;
      -- CWDKK is between DSBV and QNCCK
      Input (21, CWDKK) := 2.0;
      Input (21, DSBV) := -1.0;
      Input (21, QNCCK) := -1.0;
      Input (21, COORD_X) := 0.0;
      Input (21, COORD_Y) := 0.0;
      -- FDCNSJ is -346,-58 from BKP
      Input (22, FDCNSJ) := 1.0;
      Input (22, BKP) := -1.0;
      Input (22, COORD_X) := -346.0;
      Input (22, COORD_Y) := -58.0;
      -- RCSPP is +36,+7 from GM
      Input (23, RCSPP) := 1.0;
      Input (23, GM) := -1.0;
      Input (23, COORD_X) := +36.0;
      Input (23, COORD_Y) := +7.0;
      -- WJGJDP is +54,+113 from RSC
      Input (24, WJGJDP) := 1.0;
      Input (24, RSC) := -1.0;
      Input (24, COORD_X) := +54.0;
      Input (24, COORD_Y) := +113.0;
      -- TDQFQF is -98,+97 from NSR
      Input (25, TDQFQF) := 1.0;
      Input (25, NSR) := -1.0;
      Input (25, COORD_X) := -98.0;
      Input (25, COORD_Y) := +97.0;
      -- KKKW is +263,+84 from DFP
      Input (26, KKKW) := 1.0;
      Input (26, DFP) := -1.0;
      Input (26, COORD_X) := +263.0;
      Input (26, COORD_Y) := +84.0;
      -- JPFK is -13,+83 from DW
      Input (27, JPFK) := 1.0;
      Input (27, DW) := -1.0;
      Input (27, COORD_X) := -13.0;
      Input (27, COORD_Y) := +83.0;
      -- SF is -226,+124 from VDGBNH
      Input (28, SF) := 1.0;
      Input (28, VDGBNH) := -1.0;
      Input (28, COORD_X) := -226.0;
      Input (28, COORD_Y) := +124.0;
      -- QRVH is between HNHKFN and BGN
      Input (29, QRVH) := 2.0;
      Input (29, HNHKFN) := -1.0;
      Input (29, BGN) := -1.0;
      Input (29, COORD_X) := 0.0;
      Input (29, COORD_Y) := 0.0;
      -- JTBSB is +180,-336 from WKB
      Input (30, JTBSB) := 1.0;
      Input (30, WKB) := -1.0;
      Input (30, COORD_X) := +180.0;
      Input (30, COORD_Y) := -336.0;
      -- DMJF is at 17188,18080
      Input (31, DMJF) := 1.0;
      Input (31, COORD_X) := 17188.0;
      Input (31, COORD_Y) := 18080.0;
      -- HHJWVH is at 12096,19068
      Input (32, HHJWVH) := 1.0;
      Input (32, COORD_X) := 12096.0;
      Input (32, COORD_Y) := 19068.0;
      -- S is -318,-146 from C
      Input (33, S) := 1.0;
      Input (33, C) := -1.0;
      Input (33, COORD_X) := -318.0;
      Input (33, COORD_Y) := -146.0;
      -- FSQTB is +6,-133 from GPQ
      Input (34, FSQTB) := 1.0;
      Input (34, GPQ) := -1.0;
      Input (34, COORD_X) := +6.0;
      Input (34, COORD_Y) := -133.0;
      -- KV is +73,+91 from WRPCGJ
      Input (35, KV) := 1.0;
      Input (35, WRPCGJ) := -1.0;
      Input (35, COORD_X) := +73.0;
      Input (35, COORD_Y) := +91.0;
      -- SSSGFQ is between NDH and PJWF
      Input (36, SSSGFQ) := 2.0;
      Input (36, NDH) := -1.0;
      Input (36, PJWF) := -1.0;
      Input (36, COORD_X) := 0.0;
      Input (36, COORD_Y) := 0.0;
      -- JWJB is +188,-125 from QNHKG
      Input (37, JWJB) := 1.0;
      Input (37, QNHKG) := -1.0;
      Input (37, COORD_X) := +188.0;
      Input (37, COORD_Y) := -125.0;
      -- BVDM is +87,-266 from KHB
      Input (38, BVDM) := 1.0;
      Input (38, KHB) := -1.0;
      Input (38, COORD_X) := +87.0;
      Input (38, COORD_Y) := -266.0;
      -- FDV is between TBBSVB and CBC
      Input (39, FDV) := 2.0;
      Input (39, TBBSVB) := -1.0;
      Input (39, CBC) := -1.0;
      Input (39, COORD_X) := 0.0;
      Input (39, COORD_Y) := 0.0;
      -- VNTJQ is -271,+177 from GKGFVJ
      Input (40, VNTJQ) := 1.0;
      Input (40, GKGFVJ) := -1.0;
      Input (40, COORD_X) := -271.0;
      Input (40, COORD_Y) := +177.0;
      -- WV is -282,+125 from QPBCB
      Input (41, WV) := 1.0;
      Input (41, QPBCB) := -1.0;
      Input (41, COORD_X) := -282.0;
      Input (41, COORD_Y) := +125.0;
      -- KKKW is +263,+84 from WMCK
      Input (42, KKKW) := 1.0;
      Input (42, WMCK) := -1.0;
      Input (42, COORD_X) := +263.0;
      Input (42, COORD_Y) := +84.0;
      -- WWJQ is at 12991,19923
      Input (43, WWJQ) := 1.0;
      Input (43, COORD_X) := 12991.0;
      Input (43, COORD_Y) := 19923.0;
      -- P is at 12175,18276
      Input (44, P) := 1.0;
      Input (44, COORD_X) := 12175.0;
      Input (44, COORD_Y) := 18276.0;
      -- VJ is at 12327,19056
      Input (45, VJ) := 1.0;
      Input (45, COORD_X) := 12327.0;
      Input (45, COORD_Y) := 19056.0;
      -- CMDJK is +87,-266 from KHB
      Input (46, CMDJK) := 1.0;
      Input (46, KHB) := -1.0;
      Input (46, COORD_X) := +87.0;
      Input (46, COORD_Y) := -266.0;
      -- SBQVSC is -251,+63 from FFWWW
      Input (47, SBQVSC) := 1.0;
      Input (47, FFWWW) := -1.0;
      Input (47, COORD_X) := -251.0;
      Input (47, COORD_Y) := +63.0;
      -- TB is +354,-187 from MSDGNS
      Input (48, TB) := 1.0;
      Input (48, MSDGNS) := -1.0;
      Input (48, COORD_X) := +354.0;
      Input (48, COORD_Y) := -187.0;
      -- BCRR is at 17284,19358
      Input (49, BCRR) := 1.0;
      Input (49, COORD_X) := 17284.0;
      Input (49, COORD_Y) := 19358.0;
      -- VJHKN is -203,-248 from BBCNQ
      Input (50, VJHKN) := 1.0;
      Input (50, BBCNQ) := -1.0;
      Input (50, COORD_X) := -203.0;
      Input (50, COORD_Y) := -248.0;
      -- RJ is +125,-308 from BKCCQ
      Input (51, RJ) := 1.0;
      Input (51, BKCCQ) := -1.0;
      Input (51, COORD_X) := +125.0;
      Input (51, COORD_Y) := -308.0;
      -- KTMT is +314,-180 from TCKF
      Input (52, KTMT) := 1.0;
      Input (52, TCKF) := -1.0;
      Input (52, COORD_X) := +314.0;
      Input (52, COORD_Y) := -180.0;
      -- MNJSMV is +322,-48 from NVHTDJ
      Input (53, MNJSMV) := 1.0;
      Input (53, NVHTDJ) := -1.0;
      Input (53, COORD_X) := +322.0;
      Input (53, COORD_Y) := -48.0;
      -- RWCJPC is at 16195,18562
      Input (54, RWCJPC) := 1.0;
      Input (54, COORD_X) := 16195.0;
      Input (54, COORD_Y) := 18562.0;
      -- NWJT is between GRS and WDMS
      Input (55, NWJT) := 2.0;
      Input (55, GRS) := -1.0;
      Input (55, WDMS) := -1.0;
      Input (55, COORD_X) := 0.0;
      Input (55, COORD_Y) := 0.0;
      -- FT is between RFRP and GVM
      Input (56, FT) := 2.0;
      Input (56, RFRP) := -1.0;
      Input (56, GVM) := -1.0;
      Input (56, COORD_X) := 0.0;
      Input (56, COORD_Y) := 0.0;
      -- QP is -266,-33 from TRCW
      Input (57, QP) := 1.0;
      Input (57, TRCW) := -1.0;
      Input (57, COORD_X) := -266.0;
      Input (57, COORD_Y) := -33.0;
      -- PBWJJF is -36,-10 from BBCNQ
      Input (58, PBWJJF) := 1.0;
      Input (58, BBCNQ) := -1.0;
      Input (58, COORD_X) := -36.0;
      Input (58, COORD_Y) := -10.0;
      -- QBHJ is -196,-69 from WHFPS
      Input (59, QBHJ) := 1.0;
      Input (59, WHFPS) := -1.0;
      Input (59, COORD_X) := -196.0;
      Input (59, COORD_Y) := -69.0;
      -- SDF is between TWQPMG and FT
      Input (60, SDF) := 2.0;
      Input (60, TWQPMG) := -1.0;
      Input (60, FT) := -1.0;
      Input (60, COORD_X) := 0.0;
      Input (60, COORD_Y) := 0.0;
      -- HPTWN is -17,-278 from VTDH
      Input (61, HPTWN) := 1.0;
      Input (61, VTDH) := -1.0;
      Input (61, COORD_X) := -17.0;
      Input (61, COORD_Y) := -278.0;
      -- JMSDR is between WSNHG and MCK
      Input (62, JMSDR) := 2.0;
      Input (62, WSNHG) := -1.0;
      Input (62, MCK) := -1.0;
      Input (62, COORD_X) := 0.0;
      Input (62, COORD_Y) := 0.0;
      -- GW is between KQTHM and PBJMJN
      Input (63, GW) := 2.0;
      Input (63, KQTHM) := -1.0;
      Input (63, PBJMJN) := -1.0;
      Input (63, COORD_X) := 0.0;
      Input (63, COORD_Y) := 0.0;
      -- HQ is between WVKHMM and RW
      Input (64, HQ) := 2.0;
      Input (64, WVKHMM) := -1.0;
      Input (64, RW) := -1.0;
      Input (64, COORD_X) := 0.0;
      Input (64, COORD_Y) := 0.0;
      -- VTV is between GRVD and BJN
      Input (65, VTV) := 2.0;
      Input (65, GRVD) := -1.0;
      Input (65, BJN) := -1.0;
      Input (65, COORD_X) := 0.0;
      Input (65, COORD_Y) := 0.0;
      -- PSNWTV is between TK and JWJB
      Input (66, PSNWTV) := 2.0;
      Input (66, TK) := -1.0;
      Input (66, JWJB) := -1.0;
      Input (66, COORD_X) := 0.0;
      Input (66, COORD_Y) := 0.0;
      -- VGPF is between TMQ and PSVR
      Input (67, VGPF) := 2.0;
      Input (67, TMQ) := -1.0;
      Input (67, PSVR) := -1.0;
      Input (67, COORD_X) := 0.0;
      Input (67, COORD_Y) := 0.0;
      -- TGT is at 16911,18635
      Input (68, TGT) := 1.0;
      Input (68, COORD_X) := 16911.0;
      Input (68, COORD_Y) := 18635.0;
      -- TBFBPJ is between CBKNP and FWJ
      Input (69, TBFBPJ) := 2.0;
      Input (69, CBKNP) := -1.0;
      Input (69, FWJ) := -1.0;
      Input (69, COORD_X) := 0.0;
      Input (69, COORD_Y) := 0.0;
      -- NJT is -119,-226 from NMCNGB
      Input (70, NJT) := 1.0;
      Input (70, NMCNGB) := -1.0;
      Input (70, COORD_X) := -119.0;
      Input (70, COORD_Y) := -226.0;
      -- SCVV is -10,+3 from MJ
      Input (71, SCVV) := 1.0;
      Input (71, MJ) := -1.0;
      Input (71, COORD_X) := -10.0;
      Input (71, COORD_Y) := +3.0;
      -- DCGK is +7,+364 from TTWGT
      Input (72, DCGK) := 1.0;
      Input (72, TTWGT) := -1.0;
      Input (72, COORD_X) := +7.0;
      Input (72, COORD_Y) := +364.0;
      -- RHW is -384,-112 from GCWP
      Input (73, RHW) := 1.0;
      Input (73, GCWP) := -1.0;
      Input (73, COORD_X) := -384.0;
      Input (73, COORD_Y) := -112.0;
      -- VHTH is between DKR and GRVCQW
      Input (74, VHTH) := 2.0;
      Input (74, DKR) := -1.0;
      Input (74, GRVCQW) := -1.0;
      Input (74, COORD_X) := 0.0;
      Input (74, COORD_Y) := 0.0;
      -- WKQNSV is -61,+125 from NTHP
      Input (75, WKQNSV) := 1.0;
      Input (75, NTHP) := -1.0;
      Input (75, COORD_X) := -61.0;
      Input (75, COORD_Y) := +125.0;
      -- JMBRSF is +12,+310 from HHJWVH
      Input (76, JMBRSF) := 1.0;
      Input (76, HHJWVH) := -1.0;
      Input (76, COORD_X) := +12.0;
      Input (76, COORD_Y) := +310.0;
      -- MCKCM is between M and JSHJD
      Input (77, MCKCM) := 2.0;
      Input (77, M) := -1.0;
      Input (77, JSHJD) := -1.0;
      Input (77, COORD_X) := 0.0;
      Input (77, COORD_Y) := 0.0;
      -- QDBT is +209,-15 from STN
      Input (78, QDBT) := 1.0;
      Input (78, STN) := -1.0;
      Input (78, COORD_X) := +209.0;
      Input (78, COORD_Y) := -15.0;
      -- BTGV is at 17471,18313
      Input (79, BTGV) := 1.0;
      Input (79, COORD_X) := 17471.0;
      Input (79, COORD_Y) := 18313.0;
      -- MFFF is -139,-254 from GMGQGK
      Input (80, MFFF) := 1.0;
      Input (80, GMGQGK) := -1.0;
      Input (80, COORD_X) := -139.0;
      Input (80, COORD_Y) := -254.0;
      -- TWTTH is -73,+4 from BGTMGW
      Input (81, TWTTH) := 1.0;
      Input (81, BGTMGW) := -1.0;
      Input (81, COORD_X) := -73.0;
      Input (81, COORD_Y) := +4.0;
      -- NMJ is between GDQB and MSW
      Input (82, NMJ) := 2.0;
      Input (82, GDQB) := -1.0;
      Input (82, MSW) := -1.0;
      Input (82, COORD_X) := 0.0;
      Input (82, COORD_Y) := 0.0;
      -- HW is between WCFFJW and DVCQF
      Input (83, HW) := 2.0;
      Input (83, WCFFJW) := -1.0;
      Input (83, DVCQF) := -1.0;
      Input (83, COORD_X) := 0.0;
      Input (83, COORD_Y) := 0.0;
      -- FBFB is +73,-4 from GPTN
      Input (84, FBFB) := 1.0;
      Input (84, GPTN) := -1.0;
      Input (84, COORD_X) := +73.0;
      Input (84, COORD_Y) := -4.0;
      -- BHRVT is +258,+133 from MFQCBT
      Input (85, BHRVT) := 1.0;
      Input (85, MFQCBT) := -1.0;
      Input (85, COORD_X) := +258.0;
      Input (85, COORD_Y) := +133.0;
      -- SRKK is between TFH and RTD
      Input (86, SRKK) := 2.0;
      Input (86, TFH) := -1.0;
      Input (86, RTD) := -1.0;
      Input (86, COORD_X) := 0.0;
      Input (86, COORD_Y) := 0.0;
      -- JSN is at 13075,20073
      Input (87, JSN) := 1.0;
      Input (87, COORD_X) := 13075.0;
      Input (87, COORD_Y) := 20073.0;
      -- MRQWR is between QVHWS and WHFPS
      Input (88, MRQWR) := 2.0;
      Input (88, QVHWS) := -1.0;
      Input (88, WHFPS) := -1.0;
      Input (88, COORD_X) := 0.0;
      Input (88, COORD_Y) := 0.0;
      -- HCQS is +230,+37 from MMFPVH
      Input (89, HCQS) := 1.0;
      Input (89, MMFPVH) := -1.0;
      Input (89, COORD_X) := +230.0;
      Input (89, COORD_Y) := +37.0;
      -- FNB is -259,+63 from CHDSG
      Input (90, FNB) := 1.0;
      Input (90, CHDSG) := -1.0;
      Input (90, COORD_X) := -259.0;
      Input (90, COORD_Y) := +63.0;
      -- NVHTDJ is +146,-110 from KQQHW
      Input (91, NVHTDJ) := 1.0;
      Input (91, KQQHW) := -1.0;
      Input (91, COORD_X) := +146.0;
      Input (91, COORD_Y) := -110.0;
      -- BFR is at 12117,19630
      Input (92, BFR) := 1.0;
      Input (92, COORD_X) := 12117.0;
      Input (92, COORD_Y) := 19630.0;
      -- KTMT is +314,-180 from SWB
      Input (93, KTMT) := 1.0;
      Input (93, SWB) := -1.0;
      Input (93, COORD_X) := +314.0;
      Input (93, COORD_Y) := -180.0;
      -- PFF is between CR and JPMH
      Input (94, PFF) := 2.0;
      Input (94, CR) := -1.0;
      Input (94, JPMH) := -1.0;
      Input (94, COORD_X) := 0.0;
      Input (94, COORD_Y) := 0.0;
      -- SGV is between SSV and VM
      Input (95, SGV) := 2.0;
      Input (95, SSV) := -1.0;
      Input (95, VM) := -1.0;
      Input (95, COORD_X) := 0.0;
      Input (95, COORD_Y) := 0.0;
      -- QR is at 18155,19739
      Input (96, QR) := 1.0;
      Input (96, COORD_X) := 18155.0;
      Input (96, COORD_Y) := 19739.0;
      -- HHBW is -172,+49 from MCRB
      Input (97, HHBW) := 1.0;
      Input (97, MCRB) := -1.0;
      Input (97, COORD_X) := -172.0;
      Input (97, COORD_Y) := +49.0;
      -- CWVK is +325,-283 from KKPGMG
      Input (98, CWVK) := 1.0;
      Input (98, KKPGMG) := -1.0;
      Input (98, COORD_X) := +325.0;
      Input (98, COORD_Y) := -283.0;
      -- KCSTDB is between QWGPKJ and TKK
      Input (99, KCSTDB) := 2.0;
      Input (99, QWGPKJ) := -1.0;
      Input (99, TKK) := -1.0;
      Input (99, COORD_X) := 0.0;
      Input (99, COORD_Y) := 0.0;
      -- PHTF is -213,+34 from MCKCM
      Input (100, PHTF) := 1.0;
      Input (100, MCKCM) := -1.0;
      Input (100, COORD_X) := -213.0;
      Input (100, COORD_Y) := +34.0;
      -- QMPCD is between JFPRQ and HHSBDH
      Input (101, QMPCD) := 2.0;
      Input (101, JFPRQ) := -1.0;
      Input (101, HHSBDH) := -1.0;
      Input (101, COORD_X) := 0.0;
      Input (101, COORD_Y) := 0.0;
      -- GDTKP is +47,+33 from MND
      Input (102, GDTKP) := 1.0;
      Input (102, MND) := -1.0;
      Input (102, COORD_X) := +47.0;
      Input (102, COORD_Y) := +33.0;
      -- WDCPTD is between HPNM and CWVK
      Input (103, WDCPTD) := 2.0;
      Input (103, HPNM) := -1.0;
      Input (103, CWVK) := -1.0;
      Input (103, COORD_X) := 0.0;
      Input (103, COORD_Y) := 0.0;
      -- FGQDMN is between MWD and QJGHV
      Input (104, FGQDMN) := 2.0;
      Input (104, MWD) := -1.0;
      Input (104, QJGHV) := -1.0;
      Input (104, COORD_X) := 0.0;
      Input (104, COORD_Y) := 0.0;
      -- NG is -286,+90 from D
      Input (105, NG) := 1.0;
      Input (105, D) := -1.0;
      Input (105, COORD_X) := -286.0;
      Input (105, COORD_Y) := +90.0;
      -- QJHSP is between VH and FDV
      Input (106, QJHSP) := 2.0;
      Input (106, VH) := -1.0;
      Input (106, FDV) := -1.0;
      Input (106, COORD_X) := 0.0;
      Input (106, COORD_Y) := 0.0;
      -- JFRGT is -180,-232 from TBBSVB
      Input (107, JFRGT) := 1.0;
      Input (107, TBBSVB) := -1.0;
      Input (107, COORD_X) := -180.0;
      Input (107, COORD_Y) := -232.0;
      -- WGRKKG is -70,+331 from PKS
      Input (108, WGRKKG) := 1.0;
      Input (108, PKS) := -1.0;
      Input (108, COORD_X) := -70.0;
      Input (108, COORD_Y) := +331.0;
      -- NBK is between HK and BC
      Input (109, NBK) := 2.0;
      Input (109, HK) := -1.0;
      Input (109, BC) := -1.0;
      Input (109, COORD_X) := 0.0;
      Input (109, COORD_Y) := 0.0;
      -- SCQ is between PNDC and THVDM
      Input (110, SCQ) := 2.0;
      Input (110, PNDC) := -1.0;
      Input (110, THVDM) := -1.0;
      Input (110, COORD_X) := 0.0;
      Input (110, COORD_Y) := 0.0;
      -- DWG is between VWDGHV and TV
      Input (111, DWG) := 2.0;
      Input (111, VWDGHV) := -1.0;
      Input (111, TV) := -1.0;
      Input (111, COORD_X) := 0.0;
      Input (111, COORD_Y) := 0.0;
      -- RJ is at 17116,19526
      Input (112, RJ) := 1.0;
      Input (112, COORD_X) := 17116.0;
      Input (112, COORD_Y) := 19526.0;
      -- TRP is +203,+50 from FDDRMC
      Input (113, TRP) := 1.0;
      Input (113, FDDRMC) := -1.0;
      Input (113, COORD_X) := +203.0;
      Input (113, COORD_Y) := +50.0;
      -- JMWM is -173,+73 from MJRKQF
      Input (114, JMWM) := 1.0;
      Input (114, MJRKQF) := -1.0;
      Input (114, COORD_X) := -173.0;
      Input (114, COORD_Y) := +73.0;
      -- B is at 12225,20379
      Input (115, B) := 1.0;
      Input (115, COORD_X) := 12225.0;
      Input (115, COORD_Y) := 20379.0;
      -- KNGQS is -174,+87 from HRRV
      Input (116, KNGQS) := 1.0;
      Input (116, HRRV) := -1.0;
      Input (116, COORD_X) := -174.0;
      Input (116, COORD_Y) := +87.0;
      -- SKNVM is +125,-308 from BKCCQ
      Input (117, SKNVM) := 1.0;
      Input (117, BKCCQ) := -1.0;
      Input (117, COORD_X) := +125.0;
      Input (117, COORD_Y) := -308.0;
      -- HRSK is +43,+102 from KDQRFN
      Input (118, HRSK) := 1.0;
      Input (118, KDQRFN) := -1.0;
      Input (118, COORD_X) := +43.0;
      Input (118, COORD_Y) := +102.0;
      -- WHCR is between CWB and QH
      Input (119, WHCR) := 2.0;
      Input (119, CWB) := -1.0;
      Input (119, QH) := -1.0;
      Input (119, COORD_X) := 0.0;
      Input (119, COORD_Y) := 0.0;
      -- VNTJQ is -271,+177 from VS
      Input (120, VNTJQ) := 1.0;
      Input (120, VS) := -1.0;
      Input (120, COORD_X) := -271.0;
      Input (120, COORD_Y) := +177.0;
      -- JNH is at 17141,19238
      Input (121, JNH) := 1.0;
      Input (121, COORD_X) := 17141.0;
      Input (121, COORD_Y) := 19238.0;
      -- WBPNM is between HNW and JFSH
      Input (122, WBPNM) := 2.0;
      Input (122, HNW) := -1.0;
      Input (122, JFSH) := -1.0;
      Input (122, COORD_X) := 0.0;
      Input (122, COORD_Y) := 0.0;
      -- BKP is between VSTN and JRTB
      Input (123, BKP) := 2.0;
      Input (123, VSTN) := -1.0;
      Input (123, JRTB) := -1.0;
      Input (123, COORD_X) := 0.0;
      Input (123, COORD_Y) := 0.0;
      -- KNGQS is at 16484,19689
      Input (124, KNGQS) := 1.0;
      Input (124, COORD_X) := 16484.0;
      Input (124, COORD_Y) := 19689.0;
      -- DPJD is +90,-107 from NGMCHW
      Input (125, DPJD) := 1.0;
      Input (125, NGMCHW) := -1.0;
      Input (125, COORD_X) := +90.0;
      Input (125, COORD_Y) := -107.0;
      -- JFSH is +76,+16 from NQBMND
      Input (126, JFSH) := 1.0;
      Input (126, NQBMND) := -1.0;
      Input (126, COORD_X) := +76.0;
      Input (126, COORD_Y) := +16.0;
      -- VDGBNH is between PJW and BNHRT
      Input (127, VDGBNH) := 2.0;
      Input (127, PJW) := -1.0;
      Input (127, BNHRT) := -1.0;
      Input (127, COORD_X) := 0.0;
      Input (127, COORD_Y) := 0.0;
      -- FJ is -12,+119 from TJJG
      Input (128, FJ) := 1.0;
      Input (128, TJJG) := -1.0;
      Input (128, COORD_X) := -12.0;
      Input (128, COORD_Y) := +119.0;
      -- KWRP is -157,-16 from QHCQCQ
      Input (129, KWRP) := 1.0;
      Input (129, QHCQCQ) := -1.0;
      Input (129, COORD_X) := -157.0;
      Input (129, COORD_Y) := -16.0;
      -- BHKD is -94,-133 from CNSTV
      Input (130, BHKD) := 1.0;
      Input (130, CNSTV) := -1.0;
      Input (130, COORD_X) := -94.0;
      Input (130, COORD_Y) := -133.0;
      -- GV is between VJWCRR and QWNF
      Input (131, GV) := 2.0;
      Input (131, VJWCRR) := -1.0;
      Input (131, QWNF) := -1.0;
      Input (131, COORD_X) := 0.0;
      Input (131, COORD_Y) := 0.0;
      -- FCSWB is -104,-107 from MDP
      Input (132, FCSWB) := 1.0;
      Input (132, MDP) := -1.0;
      Input (132, COORD_X) := -104.0;
      Input (132, COORD_Y) := -107.0;
      -- JGRBKQ is between PWM and BQN
      Input (133, JGRBKQ) := 2.0;
      Input (133, PWM) := -1.0;
      Input (133, BQN) := -1.0;
      Input (133, COORD_X) := 0.0;
      Input (133, COORD_Y) := 0.0;
      -- RSCPR is between RVHPWW and GHSDCG
      Input (134, RSCPR) := 2.0;
      Input (134, RVHPWW) := -1.0;
      Input (134, GHSDCG) := -1.0;
      Input (134, COORD_X) := 0.0;
      Input (134, COORD_Y) := 0.0;
      -- TWKNCV is between WTHBFC and GBMSDV
      Input (135, TWKNCV) := 2.0;
      Input (135, WTHBFC) := -1.0;
      Input (135, GBMSDV) := -1.0;
      Input (135, COORD_X) := 0.0;
      Input (135, COORD_Y) := 0.0;
      -- NRCGW is -195,-45 from GFFQCQ
      Input (136, NRCGW) := 1.0;
      Input (136, GFFQCQ) := -1.0;
      Input (136, COORD_X) := -195.0;
      Input (136, COORD_Y) := -45.0;
      -- SQFGQ is +224,-139 from WBHHP
      Input (137, SQFGQ) := 1.0;
      Input (137, WBHHP) := -1.0;
      Input (137, COORD_X) := +224.0;
      Input (137, COORD_Y) := -139.0;
      -- CJN is +76,-73 from KHFN
      Input (138, CJN) := 1.0;
      Input (138, KHFN) := -1.0;
      Input (138, COORD_X) := +76.0;
      Input (138, COORD_Y) := -73.0;
      -- TBMPGF is -40,+283 from RMPFJH
      Input (139, TBMPGF) := 1.0;
      Input (139, RMPFJH) := -1.0;
      Input (139, COORD_X) := -40.0;
      Input (139, COORD_Y) := +283.0;
      -- RHFM is between NR and RSHQN
      Input (140, RHFM) := 2.0;
      Input (140, NR) := -1.0;
      Input (140, RSHQN) := -1.0;
      Input (140, COORD_X) := 0.0;
      Input (140, COORD_Y) := 0.0;
      -- NC is between RPM and VVRS
      Input (141, NC) := 2.0;
      Input (141, RPM) := -1.0;
      Input (141, VVRS) := -1.0;
      Input (141, COORD_X) := 0.0;
      Input (141, COORD_Y) := 0.0;
      -- HHBW is -172,+49 from RRCVB
      Input (142, HHBW) := 1.0;
      Input (142, RRCVB) := -1.0;
      Input (142, COORD_X) := -172.0;
      Input (142, COORD_Y) := +49.0;
      -- MWG is at 11956,18398
      Input (143, MWG) := 1.0;
      Input (143, COORD_X) := 11956.0;
      Input (143, COORD_Y) := 18398.0;
      -- DPPTT is +110,+79 from WBG
      Input (144, DPPTT) := 1.0;
      Input (144, WBG) := -1.0;
      Input (144, COORD_X) := +110.0;
      Input (144, COORD_Y) := +79.0;
      -- HCR is between DSNBC and DFDVW
      Input (145, HCR) := 2.0;
      Input (145, DSNBC) := -1.0;
      Input (145, DFDVW) := -1.0;
      Input (145, COORD_X) := 0.0;
      Input (145, COORD_Y) := 0.0;
      -- RQPSHK is between GN and FQTDNB
      Input (146, RQPSHK) := 2.0;
      Input (146, GN) := -1.0;
      Input (146, FQTDNB) := -1.0;
      Input (146, COORD_X) := 0.0;
      Input (146, COORD_Y) := 0.0;
      -- SNHN is between FCB and NGNMKJ
      Input (147, SNHN) := 2.0;
      Input (147, FCB) := -1.0;
      Input (147, NGNMKJ) := -1.0;
      Input (147, COORD_X) := 0.0;
      Input (147, COORD_Y) := 0.0;
      -- J is between PWRP and CK
      Input (148, J) := 2.0;
      Input (148, PWRP) := -1.0;
      Input (148, CK) := -1.0;
      Input (148, COORD_X) := 0.0;
      Input (148, COORD_Y) := 0.0;
      -- HCQS is +45,-48 from TRVVGD
      Input (149, HCQS) := 1.0;
      Input (149, TRVVGD) := -1.0;
      Input (149, COORD_X) := +45.0;
      Input (149, COORD_Y) := -48.0;
      -- BQN is at 16216,19050
      Input (150, BQN) := 1.0;
      Input (150, COORD_X) := 16216.0;
      Input (150, COORD_Y) := 19050.0;
      -- HRSK is +43,+102 from HRRV
      Input (151, HRSK) := 1.0;
      Input (151, HRRV) := -1.0;
      Input (151, COORD_X) := +43.0;
      Input (151, COORD_Y) := +102.0;
      -- PBWJJF is -36,-10 from NH
      Input (152, PBWJJF) := 1.0;
      Input (152, NH) := -1.0;
      Input (152, COORD_X) := -36.0;
      Input (152, COORD_Y) := -10.0;
      -- CF is +50,-214 from HJ
      Input (153, CF) := 1.0;
      Input (153, HJ) := -1.0;
      Input (153, COORD_X) := +50.0;
      Input (153, COORD_Y) := -214.0;
      -- DFDVW is -36,+101 from WJFJ
      Input (154, DFDVW) := 1.0;
      Input (154, WJFJ) := -1.0;
      Input (154, COORD_X) := -36.0;
      Input (154, COORD_Y) := +101.0;
      -- GMSKRJ is at 12641,20129
      Input (155, GMSKRJ) := 1.0;
      Input (155, COORD_X) := 12641.0;
      Input (155, COORD_Y) := 20129.0;
      -- FHPRVP is at 13224,20601
      Input (156, FHPRVP) := 1.0;
      Input (156, COORD_X) := 13224.0;
      Input (156, COORD_Y) := 20601.0;
      -- WR is between DHJMW and QMPCD
      Input (157, WR) := 2.0;
      Input (157, DHJMW) := -1.0;
      Input (157, QMPCD) := -1.0;
      Input (157, COORD_X) := 0.0;
      Input (157, COORD_Y) := 0.0;
      -- KWRP is between WSWJJ and TBFMV
      Input (158, KWRP) := 2.0;
      Input (158, WSWJJ) := -1.0;
      Input (158, TBFMV) := -1.0;
      Input (158, COORD_X) := 0.0;
      Input (158, COORD_Y) := 0.0;
      -- RHFM is between RMPPVH and RSHQN
      Input (159, RHFM) := 2.0;
      Input (159, RMPPVH) := -1.0;
      Input (159, RSHQN) := -1.0;
      Input (159, COORD_X) := 0.0;
      Input (159, COORD_Y) := 0.0;
      -- GGJNG is between V and FTD
      Input (160, GGJNG) := 2.0;
      Input (160, V) := -1.0;
      Input (160, FTD) := -1.0;
      Input (160, COORD_X) := 0.0;
      Input (160, COORD_Y) := 0.0;
      -- GF is between FJFGN and GGJNG
      Input (161, GF) := 2.0;
      Input (161, FJFGN) := -1.0;
      Input (161, GGJNG) := -1.0;
      Input (161, COORD_X) := 0.0;
      Input (161, COORD_Y) := 0.0;
      -- WFFHMK is -29,+131 from TS
      Input (162, WFFHMK) := 1.0;
      Input (162, TS) := -1.0;
      Input (162, COORD_X) := -29.0;
      Input (162, COORD_Y) := +131.0;
      -- DMK is between FW and NVW
      Input (163, DMK) := 2.0;
      Input (163, FW) := -1.0;
      Input (163, NVW) := -1.0;
      Input (163, COORD_X) := 0.0;
      Input (163, COORD_Y) := 0.0;
      -- DNRGKF is -100,-255 from MR
      Input (164, DNRGKF) := 1.0;
      Input (164, MR) := -1.0;
      Input (164, COORD_X) := -100.0;
      Input (164, COORD_Y) := -255.0;
      -- KPKP is -130,+262 from WWJQ
      Input (165, KPKP) := 1.0;
      Input (165, WWJQ) := -1.0;
      Input (165, COORD_X) := -130.0;
      Input (165, COORD_Y) := +262.0;
      -- TMQ is +166,-43 from RNTKG
      Input (166, TMQ) := 1.0;
      Input (166, RNTKG) := -1.0;
      Input (166, COORD_X) := +166.0;
      Input (166, COORD_Y) := -43.0;
      -- DW is -195,-307 from CWBCH
      Input (167, DW) := 1.0;
      Input (167, CWBCH) := -1.0;
      Input (167, COORD_X) := -195.0;
      Input (167, COORD_Y) := -307.0;
      -- FNJ is between CGMSQ and TKFPBB
      Input (168, FNJ) := 2.0;
      Input (168, CGMSQ) := -1.0;
      Input (168, TKFPBB) := -1.0;
      Input (168, COORD_X) := 0.0;
      Input (168, COORD_Y) := 0.0;
      -- NJCFGJ is between JF and CHQ
      Input (169, NJCFGJ) := 2.0;
      Input (169, JF) := -1.0;
      Input (169, CHQ) := -1.0;
      Input (169, COORD_X) := 0.0;
      Input (169, COORD_Y) := 0.0;
      -- MHQT is -93,+117 from PHKGM
      Input (170, MHQT) := 1.0;
      Input (170, PHKGM) := -1.0;
      Input (170, COORD_X) := -93.0;
      Input (170, COORD_Y) := +117.0;
      -- PBRG is between MC and QQNM
      Input (171, PBRG) := 2.0;
      Input (171, MC) := -1.0;
      Input (171, QQNM) := -1.0;
      Input (171, COORD_X) := 0.0;
      Input (171, COORD_Y) := 0.0;
      -- VSPWBT is between FTH and DFGK
      Input (172, VSPWBT) := 2.0;
      Input (172, FTH) := -1.0;
      Input (172, DFGK) := -1.0;
      Input (172, COORD_X) := 0.0;
      Input (172, COORD_Y) := 0.0;
      -- TW is -109,-108 from FHPBQ
      Input (173, TW) := 1.0;
      Input (173, FHPBQ) := -1.0;
      Input (173, COORD_X) := -109.0;
      Input (173, COORD_Y) := -108.0;
      -- MKV is +182,+79 from NK
      Input (174, MKV) := 1.0;
      Input (174, NK) := -1.0;
      Input (174, COORD_X) := +182.0;
      Input (174, COORD_Y) := +79.0;
      -- BM is between NPWCD and VGPF
      Input (175, BM) := 2.0;
      Input (175, NPWCD) := -1.0;
      Input (175, VGPF) := -1.0;
      Input (175, COORD_X) := 0.0;
      Input (175, COORD_Y) := 0.0;
      -- RNJRKW is -253,+112 from JFJT
      Input (176, RNJRKW) := 1.0;
      Input (176, JFJT) := -1.0;
      Input (176, COORD_X) := -253.0;
      Input (176, COORD_Y) := +112.0;
      -- HNVGT is between MFNKT and NRCGW
      Input (177, HNVGT) := 2.0;
      Input (177, MFNKT) := -1.0;
      Input (177, NRCGW) := -1.0;
      Input (177, COORD_X) := 0.0;
      Input (177, COORD_Y) := 0.0;
      -- QVHWS is +196,+69 from GTT
      Input (178, QVHWS) := 1.0;
      Input (178, GTT) := -1.0;
      Input (178, COORD_X) := +196.0;
      Input (178, COORD_Y) := +69.0;
      -- GCFSR is -119,+3 from DWFDWN
      Input (179, GCFSR) := 1.0;
      Input (179, DWFDWN) := -1.0;
      Input (179, COORD_X) := -119.0;
      Input (179, COORD_Y) := +3.0;
      -- TRVVGD is at 16752,19710
      Input (180, TRVVGD) := 1.0;
      Input (180, COORD_X) := 16752.0;
      Input (180, COORD_Y) := 19710.0;
      -- DQB is at 12553,18687
      Input (181, DQB) := 1.0;
      Input (181, COORD_X) := 12553.0;
      Input (181, COORD_Y) := 18687.0;
      -- WJ is between VHQ and PN
      Input (182, WJ) := 2.0;
      Input (182, VHQ) := -1.0;
      Input (182, PN) := -1.0;
      Input (182, COORD_X) := 0.0;
      Input (182, COORD_Y) := 0.0;
      -- QDFPB is between QWNF and KMM
      Input (183, QDFPB) := 2.0;
      Input (183, QWNF) := -1.0;
      Input (183, KMM) := -1.0;
      Input (183, COORD_X) := 0.0;
      Input (183, COORD_Y) := 0.0;
      -- DVJDP is -196,+136 from QS
      Input (184, DVJDP) := 1.0;
      Input (184, QS) := -1.0;
      Input (184, COORD_X) := -196.0;
      Input (184, COORD_Y) := +136.0;
      -- CHG is between WPBV and GMSKRJ
      Input (185, CHG) := 2.0;
      Input (185, WPBV) := -1.0;
      Input (185, GMSKRJ) := -1.0;
      Input (185, COORD_X) := 0.0;
      Input (185, COORD_Y) := 0.0;
      -- PJRB is +142,-310 from KMBPF
      Input (186, PJRB) := 1.0;
      Input (186, KMBPF) := -1.0;
      Input (186, COORD_X) := +142.0;
      Input (186, COORD_Y) := -310.0;
      -- NFWR is +57,-14 from FQH
      Input (187, NFWR) := 1.0;
      Input (187, FQH) := -1.0;
      Input (187, COORD_X) := +57.0;
      Input (187, COORD_Y) := -14.0;
      -- KDH is -317,+79 from QMFQHS
      Input (188, KDH) := 1.0;
      Input (188, QMFQHS) := -1.0;
      Input (188, COORD_X) := -317.0;
      Input (188, COORD_Y) := +79.0;
      -- NMT is between QHJ and QW
      Input (189, NMT) := 2.0;
      Input (189, QHJ) := -1.0;
      Input (189, QW) := -1.0;
      Input (189, COORD_X) := 0.0;
      Input (189, COORD_Y) := 0.0;
      -- VRT is between WFGQF and DVJDP
      Input (190, VRT) := 2.0;
      Input (190, WFGQF) := -1.0;
      Input (190, DVJDP) := -1.0;
      Input (190, COORD_X) := 0.0;
      Input (190, COORD_Y) := 0.0;
      -- FQTDNB is between WJHPG and BH
      Input (191, FQTDNB) := 2.0;
      Input (191, WJHPG) := -1.0;
      Input (191, BH) := -1.0;
      Input (191, COORD_X) := 0.0;
      Input (191, COORD_Y) := 0.0;
      -- NKBWMW is -224,+139 from NDB
      Input (192, NKBWMW) := 1.0;
      Input (192, NDB) := -1.0;
      Input (192, COORD_X) := -224.0;
      Input (192, COORD_Y) := +139.0;
      -- FMCCTP is +196,-136 from WFGQF
      Input (193, FMCCTP) := 1.0;
      Input (193, WFGQF) := -1.0;
      Input (193, COORD_X) := +196.0;
      Input (193, COORD_Y) := -136.0;
      -- PWDPHW is +211,+158 from TRMPSK
      Input (194, PWDPHW) := 1.0;
      Input (194, TRMPSK) := -1.0;
      Input (194, COORD_X) := +211.0;
      Input (194, COORD_Y) := +158.0;
      -- TJDGJP is +20,+179 from DM
      Input (195, TJDGJP) := 1.0;
      Input (195, DM) := -1.0;
      Input (195, COORD_X) := +20.0;
      Input (195, COORD_Y) := +179.0;
      -- PKTDJ is at 17419,18412
      Input (196, PKTDJ) := 1.0;
      Input (196, COORD_X) := 17419.0;
      Input (196, COORD_Y) := 18412.0;
      -- DJF is between PK and RPSCBQ
      Input (197, DJF) := 2.0;
      Input (197, PK) := -1.0;
      Input (197, RPSCBQ) := -1.0;
      Input (197, COORD_X) := 0.0;
      Input (197, COORD_Y) := 0.0;
      -- RGVCD is between VRSSK and GJKTD
      Input (198, RGVCD) := 2.0;
      Input (198, VRSSK) := -1.0;
      Input (198, GJKTD) := -1.0;
      Input (198, COORD_X) := 0.0;
      Input (198, COORD_Y) := 0.0;
      -- GJWWMQ is +198,+242 from RCSCF
      Input (199, GJWWMQ) := 1.0;
      Input (199, RCSCF) := -1.0;
      Input (199, COORD_X) := +198.0;
      Input (199, COORD_Y) := +242.0;
      -- QRVH is between BGN and NWGF
      Input (200, QRVH) := 2.0;
      Input (200, BGN) := -1.0;
      Input (200, NWGF) := -1.0;
      Input (200, COORD_X) := 0.0;
      Input (200, COORD_Y) := 0.0;
      -- SGV is between VM and MDMR
      Input (201, SGV) := 2.0;
      Input (201, VM) := -1.0;
      Input (201, MDMR) := -1.0;
      Input (201, COORD_X) := 0.0;
      Input (201, COORD_Y) := 0.0;
      -- VD is between QBHJ and GTT
      Input (202, VD) := 2.0;
      Input (202, QBHJ) := -1.0;
      Input (202, GTT) := -1.0;
      Input (202, COORD_X) := 0.0;
      Input (202, COORD_Y) := 0.0;
      -- JWJK is between DKF and JG
      Input (203, JWJK) := 2.0;
      Input (203, DKF) := -1.0;
      Input (203, JG) := -1.0;
      Input (203, COORD_X) := 0.0;
      Input (203, COORD_Y) := 0.0;
      -- MCJHH is between MND and BHFV
      Input (204, MCJHH) := 2.0;
      Input (204, MND) := -1.0;
      Input (204, BHFV) := -1.0;
      Input (204, COORD_X) := 0.0;
      Input (204, COORD_Y) := 0.0;
      -- BD is +68,-157 from BJFPHJ
      Input (205, BD) := 1.0;
      Input (205, BJFPHJ) := -1.0;
      Input (205, COORD_X) := +68.0;
      Input (205, COORD_Y) := -157.0;
      -- TKM is +183,-189 from FRWJVC
      Input (206, TKM) := 1.0;
      Input (206, FRWJVC) := -1.0;
      Input (206, COORD_X) := +183.0;
      Input (206, COORD_Y) := -189.0;
      -- JFRGT is between BKCCQ and PFNQ
      Input (207, JFRGT) := 2.0;
      Input (207, BKCCQ) := -1.0;
      Input (207, PFNQ) := -1.0;
      Input (207, COORD_X) := 0.0;
      Input (207, COORD_Y) := 0.0;
      -- FWJ is -52,+71 from MBC
      Input (208, FWJ) := 1.0;
      Input (208, MBC) := -1.0;
      Input (208, COORD_X) := -52.0;
      Input (208, COORD_Y) := +71.0;
      -- VR is -243,+30 from MRQWR
      Input (209, VR) := 1.0;
      Input (209, MRQWR) := -1.0;
      Input (209, COORD_X) := -243.0;
      Input (209, COORD_Y) := +30.0;
      -- HNMSD is at 17423,19296
      Input (210, HNMSD) := 1.0;
      Input (210, COORD_X) := 17423.0;
      Input (210, COORD_Y) := 19296.0;
      -- SNHN is between BBGMG and PPHMS
      Input (211, SNHN) := 2.0;
      Input (211, BBGMG) := -1.0;
      Input (211, PPHMS) := -1.0;
      Input (211, COORD_X) := 0.0;
      Input (211, COORD_Y) := 0.0;
      -- FHKS is between JR and PHPCN
      Input (212, FHKS) := 2.0;
      Input (212, JR) := -1.0;
      Input (212, PHPCN) := -1.0;
      Input (212, COORD_X) := 0.0;
      Input (212, COORD_Y) := 0.0;
      -- TJJG is between GCFSR and QSTBH
      Input (213, TJJG) := 2.0;
      Input (213, GCFSR) := -1.0;
      Input (213, QSTBH) := -1.0;
      Input (213, COORD_X) := 0.0;
      Input (213, COORD_Y) := 0.0;
      -- VKFRC is -117,-156 from QMJC
      Input (214, VKFRC) := 1.0;
      Input (214, QMJC) := -1.0;
      Input (214, COORD_X) := -117.0;
      Input (214, COORD_Y) := -156.0;
      -- HV is -52,+57 from QMRS
      Input (215, HV) := 1.0;
      Input (215, QMRS) := -1.0;
      Input (215, COORD_X) := -52.0;
      Input (215, COORD_Y) := +57.0;
      -- WPBV is at 13161,20813
      Input (216, WPBV) := 1.0;
      Input (216, COORD_X) := 13161.0;
      Input (216, COORD_Y) := 20813.0;
      -- JQJ is between QCGVH and BF
      Input (217, JQJ) := 2.0;
      Input (217, QCGVH) := -1.0;
      Input (217, BF) := -1.0;
      Input (217, COORD_X) := 0.0;
      Input (217, COORD_Y) := 0.0;
      -- VKW is between JMVDGF and QV
      Input (218, VKW) := 2.0;
      Input (218, JMVDGF) := -1.0;
      Input (218, QV) := -1.0;
      Input (218, COORD_X) := 0.0;
      Input (218, COORD_Y) := 0.0;
      -- SMTRR is between CVCBDP and JGDJSR
      Input (219, SMTRR) := 2.0;
      Input (219, CVCBDP) := -1.0;
      Input (219, JGDJSR) := -1.0;
      Input (219, COORD_X) := 0.0;
      Input (219, COORD_Y) := 0.0;
      -- TJ is -386,-36 from CHG
      Input (220, TJ) := 1.0;
      Input (220, CHG) := -1.0;
      Input (220, COORD_X) := -386.0;
      Input (220, COORD_Y) := -36.0;
      -- CFGFK is between MGDTD and PWBBGD
      Input (221, CFGFK) := 2.0;
      Input (221, MGDTD) := -1.0;
      Input (221, PWBBGD) := -1.0;
      Input (221, COORD_X) := 0.0;
      Input (221, COORD_Y) := 0.0;
      -- SR is -162,-72 from BSP
      Input (222, SR) := 1.0;
      Input (222, BSP) := -1.0;
      Input (222, COORD_X) := -162.0;
      Input (222, COORD_Y) := -72.0;
      -- KQQPFG is -201,+136 from GMFVRS
      Input (223, KQQPFG) := 1.0;
      Input (223, GMFVRS) := -1.0;
      Input (223, COORD_X) := -201.0;
      Input (223, COORD_Y) := +136.0;
      -- QSTBH is +129,+329 from MH
      Input (224, QSTBH) := 1.0;
      Input (224, MH) := -1.0;
      Input (224, COORD_X) := +129.0;
      Input (224, COORD_Y) := +329.0;
      -- RT is +14,+8 from TMBTS
      Input (225, RT) := 1.0;
      Input (225, TMBTS) := -1.0;
      Input (225, COORD_X) := +14.0;
      Input (225, COORD_Y) := +8.0;
      -- T is -29,-120 from S
      Input (226, T) := 1.0;
      Input (226, S) := -1.0;
      Input (226, COORD_X) := -29.0;
      Input (226, COORD_Y) := -120.0;
      -- CWHD is between DRCT and QWBD
      Input (227, CWHD) := 2.0;
      Input (227, DRCT) := -1.0;
      Input (227, QWBD) := -1.0;
      Input (227, COORD_X) := 0.0;
      Input (227, COORD_Y) := 0.0;
      -- GGK is between CRMMW and SHKRKG
      Input (228, GGK) := 2.0;
      Input (228, CRMMW) := -1.0;
      Input (228, SHKRKG) := -1.0;
      Input (228, COORD_X) := 0.0;
      Input (228, COORD_Y) := 0.0;
      -- WCQSQS is between MWK and WRSKM
      Input (229, WCQSQS) := 2.0;
      Input (229, MWK) := -1.0;
      Input (229, WRSKM) := -1.0;
      Input (229, COORD_X) := 0.0;
      Input (229, COORD_Y) := 0.0;
      -- CHHBQS is at 18080,19845
      Input (230, CHHBQS) := 1.0;
      Input (230, COORD_X) := 18080.0;
      Input (230, COORD_Y) := 19845.0;
      -- BCDW is between JB and B
      Input (231, BCDW) := 2.0;
      Input (231, JB) := -1.0;
      Input (231, B) := -1.0;
      Input (231, COORD_X) := 0.0;
      Input (231, COORD_Y) := 0.0;
      -- WRRR is at 17246,19558
      Input (232, WRRR) := 1.0;
      Input (232, COORD_X) := 17246.0;
      Input (232, COORD_Y) := 19558.0;
      -- NRTQMN is at 17169,19855
      Input (233, NRTQMN) := 1.0;
      Input (233, COORD_X) := 17169.0;
      Input (233, COORD_Y) := 19855.0;
      -- GNNKW is between NTFHJ and NSWG
      Input (234, GNNKW) := 2.0;
      Input (234, NTFHJ) := -1.0;
      Input (234, NSWG) := -1.0;
      Input (234, COORD_X) := 0.0;
      Input (234, COORD_Y) := 0.0;
      -- NGJ is between MKV and MFFF
      Input (235, NGJ) := 2.0;
      Input (235, MKV) := -1.0;
      Input (235, MFFF) := -1.0;
      Input (235, COORD_X) := 0.0;
      Input (235, COORD_Y) := 0.0;
      -- MRFPJ is at 17132,18914
      Input (236, MRFPJ) := 1.0;
      Input (236, COORD_X) := 17132.0;
      Input (236, COORD_Y) := 18914.0;
      -- JQ is between R and RTVHW
      Input (237, JQ) := 2.0;
      Input (237, R) := -1.0;
      Input (237, RTVHW) := -1.0;
      Input (237, COORD_X) := 0.0;
      Input (237, COORD_Y) := 0.0;
      -- SMV is at 17927,18665
      Input (238, SMV) := 1.0;
      Input (238, COORD_X) := 17927.0;
      Input (238, COORD_Y) := 18665.0;
      -- RFRP is at 15693,19083
      Input (239, RFRP) := 1.0;
      Input (239, COORD_X) := 15693.0;
      Input (239, COORD_Y) := 19083.0;
      -- R is at 12478,18777
      Input (240, R) := 1.0;
      Input (240, COORD_X) := 12478.0;
      Input (240, COORD_Y) := 18777.0;
      -- RT is +14,+8 from WKQNSV
      Input (241, RT) := 1.0;
      Input (241, WKQNSV) := -1.0;
      Input (241, COORD_X) := +14.0;
      Input (241, COORD_Y) := +8.0;
      -- KG is at 12123,19538
      Input (242, KG) := 1.0;
      Input (242, COORD_X) := 12123.0;
      Input (242, COORD_Y) := 19538.0;
      -- JT is +289,-37 from WRRNGH
      Input (243, JT) := 1.0;
      Input (243, WRRNGH) := -1.0;
      Input (243, COORD_X) := +289.0;
      Input (243, COORD_Y) := -37.0;
      -- CRTSVW is -97,+19 from MVS
      Input (244, CRTSVW) := 1.0;
      Input (244, MVS) := -1.0;
      Input (244, COORD_X) := -97.0;
      Input (244, COORD_Y) := +19.0;
      -- CJP is between TRB and RVTWS
      Input (245, CJP) := 2.0;
      Input (245, TRB) := -1.0;
      Input (245, RVTWS) := -1.0;
      Input (245, COORD_X) := 0.0;
      Input (245, COORD_Y) := 0.0;
      -- MRD is between NSDMCN and TJ
      Input (246, MRD) := 2.0;
      Input (246, NSDMCN) := -1.0;
      Input (246, TJ) := -1.0;
      Input (246, COORD_X) := 0.0;
      Input (246, COORD_Y) := 0.0;
      -- RGBV is -91,-140 from THVDM
      Input (247, RGBV) := 1.0;
      Input (247, THVDM) := -1.0;
      Input (247, COORD_X) := -91.0;
      Input (247, COORD_Y) := -140.0;
      -- VRSSK is between TVN and RRSSNR
      Input (248, VRSSK) := 2.0;
      Input (248, TVN) := -1.0;
      Input (248, RRSSNR) := -1.0;
      Input (248, COORD_X) := 0.0;
      Input (248, COORD_Y) := 0.0;
      -- N is -109,-168 from W
      Input (249, N) := 1.0;
      Input (249, W) := -1.0;
      Input (249, COORD_X) := -109.0;
      Input (249, COORD_Y) := -168.0;
      -- QQ is -76,-16 from HNW
      Input (250, QQ) := 1.0;
      Input (250, HNW) := -1.0;
      Input (250, COORD_X) := -76.0;
      Input (250, COORD_Y) := -16.0;
      -- QR is +123,-21 from SSHKJN
      Input (251, QR) := 1.0;
      Input (251, SSHKJN) := -1.0;
      Input (251, COORD_X) := +123.0;
      Input (251, COORD_Y) := -21.0;
      -- CWHD is between DRCT and RDJD
      Input (252, CWHD) := 2.0;
      Input (252, DRCT) := -1.0;
      Input (252, RDJD) := -1.0;
      Input (252, COORD_X) := 0.0;
      Input (252, COORD_Y) := 0.0;
      -- BFQGF is at 17207,19563
      Input (253, BFQGF) := 1.0;
      Input (253, COORD_X) := 17207.0;
      Input (253, COORD_Y) := 19563.0;
      -- GDQB is -259,-103 from CVCBDP
      Input (254, GDQB) := 1.0;
      Input (254, CVCBDP) := -1.0;
      Input (254, COORD_X) := -259.0;
      Input (254, COORD_Y) := -103.0;
      -- NFWR is +386,+318 from JBBSR
      Input (255, NFWR) := 1.0;
      Input (255, JBBSR) := -1.0;
      Input (255, COORD_X) := +386.0;
      Input (255, COORD_Y) := +318.0;
      -- WJGJDP is +54,+113 from CWBCH
      Input (256, WJGJDP) := 1.0;
      Input (256, CWBCH) := -1.0;
      Input (256, COORD_X) := +54.0;
      Input (256, COORD_Y) := +113.0;
      -- KQQPFG is -201,+136 from WQRDT
      Input (257, KQQPFG) := 1.0;
      Input (257, WQRDT) := -1.0;
      Input (257, COORD_X) := -201.0;
      Input (257, COORD_Y) := +136.0;
      -- SGKPC is -47,-83 from VDGBNH
      Input (258, SGKPC) := 1.0;
      Input (258, VDGBNH) := -1.0;
      Input (258, COORD_X) := -47.0;
      Input (258, COORD_Y) := -83.0;
      -- WR is at 16059,19125
      Input (259, WR) := 1.0;
      Input (259, COORD_X) := 16059.0;
      Input (259, COORD_Y) := 19125.0;
      -- FDDRMC is between QTMQ and QWGPKJ
      Input (260, FDDRMC) := 2.0;
      Input (260, QTMQ) := -1.0;
      Input (260, QWGPKJ) := -1.0;
      Input (260, COORD_X) := 0.0;
      Input (260, COORD_Y) := 0.0;
      -- HV is +74,-32 from RFPNVB
      Input (261, HV) := 1.0;
      Input (261, RFPNVB) := -1.0;
      Input (261, COORD_X) := +74.0;
      Input (261, COORD_Y) := -32.0;
      -- HCV is between MSVM and QVJTS
      Input (262, HCV) := 2.0;
      Input (262, MSVM) := -1.0;
      Input (262, QVJTS) := -1.0;
      Input (262, COORD_X) := 0.0;
      Input (262, COORD_Y) := 0.0;
      -- WTHR is at 12794,20222
      Input (263, WTHR) := 1.0;
      Input (263, COORD_X) := 12794.0;
      Input (263, COORD_Y) := 20222.0;
      -- FFWWW is between HWNHM and GM
      Input (264, FFWWW) := 2.0;
      Input (264, HWNHM) := -1.0;
      Input (264, GM) := -1.0;
      Input (264, COORD_X) := 0.0;
      Input (264, COORD_Y) := 0.0;
      -- TKWJ is -126,+307 from QQNM
      Input (265, TKWJ) := 1.0;
      Input (265, QQNM) := -1.0;
      Input (265, COORD_X) := -126.0;
      Input (265, COORD_Y) := +307.0;
      -- PGMT is -66,+38 from CMK
      Input (266, PGMT) := 1.0;
      Input (266, CMK) := -1.0;
      Input (266, COORD_X) := -66.0;
      Input (266, COORD_Y) := +38.0;
      -- PJW is between NKBWMW and WBHHP
      Input (267, PJW) := 2.0;
      Input (267, NKBWMW) := -1.0;
      Input (267, WBHHP) := -1.0;
      Input (267, COORD_X) := 0.0;
      Input (267, COORD_Y) := 0.0;
      -- HFC is between PPKD and HTBCPQ
      Input (268, HFC) := 2.0;
      Input (268, PPKD) := -1.0;
      Input (268, HTBCPQ) := -1.0;
      Input (268, COORD_X) := 0.0;
      Input (268, COORD_Y) := 0.0;
      -- FWB is -59,-271 from DJ
      Input (269, FWB) := 1.0;
      Input (269, DJ) := -1.0;
      Input (269, COORD_X) := -59.0;
      Input (269, COORD_Y) := -271.0;
      -- SF is -226,+124 from QQMR
      Input (270, SF) := 1.0;
      Input (270, QQMR) := -1.0;
      Input (270, COORD_X) := -226.0;
      Input (270, COORD_Y) := +124.0;
      -- NTGGCT is +90,-107 from NGMCHW
      Input (271, NTGGCT) := 1.0;
      Input (271, NGMCHW) := -1.0;
      Input (271, COORD_X) := +90.0;
      Input (271, COORD_Y) := -107.0;
      -- HHTRD is +19,+158 from TT
      Input (272, HHTRD) := 1.0;
      Input (272, TT) := -1.0;
      Input (272, COORD_X) := +19.0;
      Input (272, COORD_Y) := +158.0;
      -- SHOVEL is +88,-104 from NHFKSF
      Input (273, SHOVEL) := 1.0;
      Input (273, NHFKSF) := -1.0;
      Input (273, COORD_X) := +88.0;
      Input (273, COORD_Y) := -104.0;
      -- MPKNKQ is +14,-72 from GNG
      Input (274, MPKNKQ) := 1.0;
      Input (274, GNG) := -1.0;
      Input (274, COORD_X) := +14.0;
      Input (274, COORD_Y) := -72.0;
      -- D is -5,+336 from CN
      Input (275, D) := 1.0;
      Input (275, CN) := -1.0;
      Input (275, COORD_X) := -5.0;
      Input (275, COORD_Y) := +336.0;
      -- KPF is +83,+78 from QPFVRB
      Input (276, KPF) := 1.0;
      Input (276, QPFVRB) := -1.0;
      Input (276, COORD_X) := +83.0;
      Input (276, COORD_Y) := +78.0;
      -- CNQKQQ is between DBMDQ and HQ
      Input (277, CNQKQQ) := 2.0;
      Input (277, DBMDQ) := -1.0;
      Input (277, HQ) := -1.0;
      Input (277, COORD_X) := 0.0;
      Input (277, COORD_Y) := 0.0;
      -- BHCDWW is -80,-13 from VQRT
      Input (278, BHCDWW) := 1.0;
      Input (278, VQRT) := -1.0;
      Input (278, COORD_X) := -80.0;
      Input (278, COORD_Y) := -13.0;
      -- WRRNGH is -259,+63 from CHDSG
      Input (279, WRRNGH) := 1.0;
      Input (279, CHDSG) := -1.0;
      Input (279, COORD_X) := -259.0;
      Input (279, COORD_Y) := +63.0;
      -- WGW is between VSSQP and TSBMD
      Input (280, WGW) := 2.0;
      Input (280, VSSQP) := -1.0;
      Input (280, TSBMD) := -1.0;
      Input (280, COORD_X) := 0.0;
      Input (280, COORD_Y) := 0.0;
      -- MNNNW is +96,+293 from NR
      Input (281, MNNNW) := 1.0;
      Input (281, NR) := -1.0;
      Input (281, COORD_X) := +96.0;
      Input (281, COORD_Y) := +293.0;
      -- BHRVT is at 17700,18740
      Input (282, BHRVT) := 1.0;
      Input (282, COORD_X) := 17700.0;
      Input (282, COORD_Y) := 18740.0;
      -- KNQDMM is between WCFFJW and DVCQF
      Input (283, KNQDMM) := 2.0;
      Input (283, WCFFJW) := -1.0;
      Input (283, DVCQF) := -1.0;
      Input (283, COORD_X) := 0.0;
      Input (283, COORD_Y) := 0.0;
      -- PBJMJN is between GFQ and MDMK
      Input (284, PBJMJN) := 2.0;
      Input (284, GFQ) := -1.0;
      Input (284, MDMK) := -1.0;
      Input (284, COORD_X) := 0.0;
      Input (284, COORD_Y) := 0.0;
      -- HPFG is at 16426,20035
      Input (285, HPFG) := 1.0;
      Input (285, COORD_X) := 16426.0;
      Input (285, COORD_Y) := 20035.0;
      -- WSCSS is -89,+134 from BD
      Input (286, WSCSS) := 1.0;
      Input (286, BD) := -1.0;
      Input (286, COORD_X) := -89.0;
      Input (286, COORD_Y) := +134.0;
      -- WRPCGJ is +263,-101 from MVS
      Input (287, WRPCGJ) := 1.0;
      Input (287, MVS) := -1.0;
      Input (287, COORD_X) := +263.0;
      Input (287, COORD_Y) := -101.0;
      -- KP is between PBRG and HQRHWG
      Input (288, KP) := 2.0;
      Input (288, PBRG) := -1.0;
      Input (288, HQRHWG) := -1.0;
      Input (288, COORD_X) := 0.0;
      Input (288, COORD_Y) := 0.0;
      -- GCBW is at 15775,19205
      Input (289, GCBW) := 1.0;
      Input (289, COORD_X) := 15775.0;
      Input (289, COORD_Y) := 19205.0;
      -- PHHGB is at 16457,19171
      Input (290, PHHGB) := 1.0;
      Input (290, COORD_X) := 16457.0;
      Input (290, COORD_Y) := 19171.0;
      -- WGW is between BTGV and TSBMD
      Input (291, WGW) := 2.0;
      Input (291, BTGV) := -1.0;
      Input (291, TSBMD) := -1.0;
      Input (291, COORD_X) := 0.0;
      Input (291, COORD_Y) := 0.0;
      -- HQRHWG is between WRHF and KWRP
      Input (292, HQRHWG) := 2.0;
      Input (292, WRHF) := -1.0;
      Input (292, KWRP) := -1.0;
      Input (292, COORD_X) := 0.0;
      Input (292, COORD_Y) := 0.0;
      -- VR is -243,+30 from TCTSP
      Input (293, VR) := 1.0;
      Input (293, TCTSP) := -1.0;
      Input (293, COORD_X) := -243.0;
      Input (293, COORD_Y) := +30.0;
      -- NBK is between JRTB and VSTN
      Input (294, NBK) := 2.0;
      Input (294, JRTB) := -1.0;
      Input (294, VSTN) := -1.0;
      Input (294, COORD_X) := 0.0;
      Input (294, COORD_Y) := 0.0;
      -- PQJFCW is between TGT and RQD
      Input (295, PQJFCW) := 2.0;
      Input (295, TGT) := -1.0;
      Input (295, RQD) := -1.0;
      Input (295, COORD_X) := 0.0;
      Input (295, COORD_Y) := 0.0;
      -- CG is at 15254,18314
      Input (296, CG) := 1.0;
      Input (296, COORD_X) := 15254.0;
      Input (296, COORD_Y) := 18314.0;
      -- BC is -139,-254 from GMGQGK
      Input (297, BC) := 1.0;
      Input (297, GMGQGK) := -1.0;
      Input (297, COORD_X) := -139.0;
      Input (297, COORD_Y) := -254.0;
      -- MTBQCP is between PNS and SCGTFB
      Input (298, MTBQCP) := 2.0;
      Input (298, PNS) := -1.0;
      Input (298, SCGTFB) := -1.0;
      Input (298, COORD_X) := 0.0;
      Input (298, COORD_Y) := 0.0;
      -- PRSQFN is +51,+87 from TBMPGF
      Input (299, PRSQFN) := 1.0;
      Input (299, TBMPGF) := -1.0;
      Input (299, COORD_X) := +51.0;
      Input (299, COORD_Y) := +87.0;
      -- RQD is -135,-26 from VJBWQ
      Input (300, RQD) := 1.0;
      Input (300, VJBWQ) := -1.0;
      Input (300, COORD_X) := -135.0;
      Input (300, COORD_Y) := -26.0;
      -- MWSHJ is between WJFJ and NJKJM
      Input (301, MWSHJ) := 2.0;
      Input (301, WJFJ) := -1.0;
      Input (301, NJKJM) := -1.0;
      Input (301, COORD_X) := 0.0;
      Input (301, COORD_Y) := 0.0;
      -- QH is between WJCWC and RBRPSB
      Input (302, QH) := 2.0;
      Input (302, WJCWC) := -1.0;
      Input (302, RBRPSB) := -1.0;
      Input (302, COORD_X) := 0.0;
      Input (302, COORD_Y) := 0.0;
      -- VGDFB is -58,-105 from PSJKDF
      Input (303, VGDFB) := 1.0;
      Input (303, PSJKDF) := -1.0;
      Input (303, COORD_X) := -58.0;
      Input (303, COORD_Y) := -105.0;
      -- FHKS is +45,-322 from SGKT
      Input (304, FHKS) := 1.0;
      Input (304, SGKT) := -1.0;
      Input (304, COORD_X) := +45.0;
      Input (304, COORD_Y) := -322.0;
      -- VNRMKS is between WVWBJD and SKNVM
      Input (305, VNRMKS) := 2.0;
      Input (305, WVWBJD) := -1.0;
      Input (305, SKNVM) := -1.0;
      Input (305, COORD_X) := 0.0;
      Input (305, COORD_Y) := 0.0;
      -- MTHFS is between VS and WFFHMK
      Input (306, MTHFS) := 2.0;
      Input (306, VS) := -1.0;
      Input (306, WFFHMK) := -1.0;
      Input (306, COORD_X) := 0.0;
      Input (306, COORD_Y) := 0.0;
      -- PVNS is between KQ and RCSPP
      Input (307, PVNS) := 2.0;
      Input (307, KQ) := -1.0;
      Input (307, RCSPP) := -1.0;
      Input (307, COORD_X) := 0.0;
      Input (307, COORD_Y) := 0.0;
      -- V is at 12844,20123
      Input (308, V) := 1.0;
      Input (308, COORD_X) := 12844.0;
      Input (308, COORD_Y) := 20123.0;
      -- KB is at 12635,19053
      Input (309, KB) := 1.0;
      Input (309, COORD_X) := 12635.0;
      Input (309, COORD_Y) := 19053.0;
      -- CKDR is between NDH and PJWF
      Input (310, CKDR) := 2.0;
      Input (310, NDH) := -1.0;
      Input (310, PJWF) := -1.0;
      Input (310, COORD_X) := 0.0;
      Input (310, COORD_Y) := 0.0;
      -- DKF is between VS and HPFG
      Input (311, DKF) := 2.0;
      Input (311, VS) := -1.0;
      Input (311, HPFG) := -1.0;
      Input (311, COORD_X) := 0.0;
      Input (311, COORD_Y) := 0.0;
      -- TVN is between GDTKP and QPS
      Input (312, TVN) := 2.0;
      Input (312, GDTKP) := -1.0;
      Input (312, QPS) := -1.0;
      Input (312, COORD_X) := 0.0;
      Input (312, COORD_Y) := 0.0;
      -- TWF is +58,+70 from MQNQB
      Input (313, TWF) := 1.0;
      Input (313, MQNQB) := -1.0;
      Input (313, COORD_X) := +58.0;
      Input (313, COORD_Y) := +70.0;
      -- MNJSMV is at 17090,19122
      Input (314, MNJSMV) := 1.0;
      Input (314, COORD_X) := 17090.0;
      Input (314, COORD_Y) := 19122.0;
      -- PWRP is +44,+137 from FCSWB
      Input (315, PWRP) := 1.0;
      Input (315, FCSWB) := -1.0;
      Input (315, COORD_X) := +44.0;
      Input (315, COORD_Y) := +137.0;
      -- RGVCD is between HVHRF and CPV
      Input (316, RGVCD) := 2.0;
      Input (316, HVHRF) := -1.0;
      Input (316, CPV) := -1.0;
      Input (316, COORD_X) := 0.0;
      Input (316, COORD_Y) := 0.0;
      -- RVHGFP is between VWN and PBRG
      Input (317, RVHGFP) := 2.0;
      Input (317, VWN) := -1.0;
      Input (317, PBRG) := -1.0;
      Input (317, COORD_X) := 0.0;
      Input (317, COORD_Y) := 0.0;
      -- QWNF is -186,+58 from WJHPG
      Input (318, QWNF) := 1.0;
      Input (318, WJHPG) := -1.0;
      Input (318, COORD_X) := -186.0;
      Input (318, COORD_Y) := +58.0;
      -- VJQMD is between HHTCC and BNGJN
      Input (319, VJQMD) := 2.0;
      Input (319, HHTCC) := -1.0;
      Input (319, BNGJN) := -1.0;
      Input (319, COORD_X) := 0.0;
      Input (319, COORD_Y) := 0.0;
      -- PGCFJF is -229,+264 from JHFDT
      Input (320, PGCFJF) := 1.0;
      Input (320, JHFDT) := -1.0;
      Input (320, COORD_X) := -229.0;
      Input (320, COORD_Y) := +264.0;
      -- PCSP is -2,+201 from SMVQ
      Input (321, PCSP) := 1.0;
      Input (321, SMVQ) := -1.0;
      Input (321, COORD_X) := -2.0;
      Input (321, COORD_Y) := +201.0;
      -- PRSQFN is +51,+87 from MKRWNP
      Input (322, PRSQFN) := 1.0;
      Input (322, MKRWNP) := -1.0;
      Input (322, COORD_X) := +51.0;
      Input (322, COORD_Y) := +87.0;
      -- BVPFC is -336,+370 from HMR
      Input (323, BVPFC) := 1.0;
      Input (323, HMR) := -1.0;
      Input (323, COORD_X) := -336.0;
      Input (323, COORD_Y) := +370.0;
      -- RSDTKH is -190,+124 from QNCCK
      Input (324, RSDTKH) := 1.0;
      Input (324, QNCCK) := -1.0;
      Input (324, COORD_X) := -190.0;
      Input (324, COORD_Y) := +124.0;
      -- PS is at 16059,18470
      Input (325, PS) := 1.0;
      Input (325, COORD_X) := 16059.0;
      Input (325, COORD_Y) := 18470.0;
      -- WBG is at 12624,19943
      Input (326, WBG) := 1.0;
      Input (326, COORD_X) := 12624.0;
      Input (326, COORD_Y) := 19943.0;
      -- RBDR is -171,-48 from KTW
      Input (327, RBDR) := 1.0;
      Input (327, KTW) := -1.0;
      Input (327, COORD_X) := -171.0;
      Input (327, COORD_Y) := -48.0;
      -- NK is between GDK and MPWW
      Input (328, NK) := 2.0;
      Input (328, GDK) := -1.0;
      Input (328, MPWW) := -1.0;
      Input (328, COORD_X) := 0.0;
      Input (328, COORD_Y) := 0.0;
      -- TRP is +203,+50 from MTBQCP
      Input (329, TRP) := 1.0;
      Input (329, MTBQCP) := -1.0;
      Input (329, COORD_X) := +203.0;
      Input (329, COORD_Y) := +50.0;
      -- H is between KR and FCB
      Input (330, H) := 2.0;
      Input (330, KR) := -1.0;
      Input (330, FCB) := -1.0;
      Input (330, COORD_X) := 0.0;
      Input (330, COORD_Y) := 0.0;
      -- VVJ is -202,+45 from KKVJ
      Input (331, VVJ) := 1.0;
      Input (331, KKVJ) := -1.0;
      Input (331, COORD_X) := -202.0;
      Input (331, COORD_Y) := +45.0;
      -- VQDVW is +55,+96 from VJWCRR
      Input (332, VQDVW) := 1.0;
      Input (332, VJWCRR) := -1.0;
      Input (332, COORD_X) := +55.0;
      Input (332, COORD_Y) := +96.0;
      -- QMFQHS is -80,-171 from BM
      Input (333, QMFQHS) := 1.0;
      Input (333, BM) := -1.0;
      Input (333, COORD_X) := -80.0;
      Input (333, COORD_Y) := -171.0;
      -- PMBH is +133,-29 from BPSM
      Input (334, PMBH) := 1.0;
      Input (334, BPSM) := -1.0;
      Input (334, COORD_X) := +133.0;
      Input (334, COORD_Y) := -29.0;
      -- QVKVPB is at 12065,19258
      Input (335, QVKVPB) := 1.0;
      Input (335, COORD_X) := 12065.0;
      Input (335, COORD_Y) := 19258.0;
      -- JNH is -99,-160 from PPR
      Input (336, JNH) := 1.0;
      Input (336, PPR) := -1.0;
      Input (336, COORD_X) := -99.0;
      Input (336, COORD_Y) := -160.0;
      -- KKPGMG is between WRNNFC and QVKVPB
      Input (337, KKPGMG) := 2.0;
      Input (337, WRNNFC) := -1.0;
      Input (337, QVKVPB) := -1.0;
      Input (337, COORD_X) := 0.0;
      Input (337, COORD_Y) := 0.0;
      -- CPMFS is -119,+3 from DWFDWN
      Input (338, CPMFS) := 1.0;
      Input (338, DWFDWN) := -1.0;
      Input (338, COORD_X) := -119.0;
      Input (338, COORD_Y) := +3.0;
      -- TMC is between QS and FMCCTP
      Input (339, TMC) := 2.0;
      Input (339, QS) := -1.0;
      Input (339, FMCCTP) := -1.0;
      Input (339, COORD_X) := 0.0;
      Input (339, COORD_Y) := 0.0;
      -- CFMHC is at 17334,19485
      Input (340, CFMHC) := 1.0;
      Input (340, COORD_X) := 17334.0;
      Input (340, COORD_Y) := 19485.0;
      -- JKRSM is at 16738,19034
      Input (341, JKRSM) := 1.0;
      Input (341, COORD_X) := 16738.0;
      Input (341, COORD_Y) := 19034.0;
      -- HTPHB is between MFFF and RFPNVB
      Input (342, HTPHB) := 2.0;
      Input (342, MFFF) := -1.0;
      Input (342, RFPNVB) := -1.0;
      Input (342, COORD_X) := 0.0;
      Input (342, COORD_Y) := 0.0;
      -- TQSCBK is between RTQMSV and NCHJ
      Input (343, TQSCBK) := 2.0;
      Input (343, RTQMSV) := -1.0;
      Input (343, NCHJ) := -1.0;
      Input (343, COORD_X) := 0.0;
      Input (343, COORD_Y) := 0.0;
      -- WRFV is between WCQSQS and GTBBBS
      Input (344, WRFV) := 2.0;
      Input (344, WCQSQS) := -1.0;
      Input (344, GTBBBS) := -1.0;
      Input (344, COORD_X) := 0.0;
      Input (344, COORD_Y) := 0.0;
      -- GRCV is +30,+115 from KWCM
      Input (345, GRCV) := 1.0;
      Input (345, KWCM) := -1.0;
      Input (345, COORD_X) := +30.0;
      Input (345, COORD_Y) := +115.0;
      -- VVKG is -272,-30 from PCTP
      Input (346, VVKG) := 1.0;
      Input (346, PCTP) := -1.0;
      Input (346, COORD_X) := -272.0;
      Input (346, COORD_Y) := -30.0;
      -- FPQ is at 17329,19341
      Input (347, FPQ) := 1.0;
      Input (347, COORD_X) := 17329.0;
      Input (347, COORD_Y) := 19341.0;
      -- KWBMJF is between BQ and JKWCP
      Input (348, KWBMJF) := 2.0;
      Input (348, BQ) := -1.0;
      Input (348, JKWCP) := -1.0;
      Input (348, COORD_X) := 0.0;
      Input (348, COORD_Y) := 0.0;
      -- WVKHMM is +262,-62 from VQRT
      Input (349, WVKHMM) := 1.0;
      Input (349, VQRT) := -1.0;
      Input (349, COORD_X) := +262.0;
      Input (349, COORD_Y) := -62.0;
      -- SRKK is at 17054,18274
      Input (350, SRKK) := 1.0;
      Input (350, COORD_X) := 17054.0;
      Input (350, COORD_Y) := 18274.0;
      -- W is +3,-283 from TBFBPJ
      Input (351, W) := 1.0;
      Input (351, TBFBPJ) := -1.0;
      Input (351, COORD_X) := +3.0;
      Input (351, COORD_Y) := -283.0;
      -- SPRT is -249,+110 from PFPFQ
      Input (352, SPRT) := 1.0;
      Input (352, PFPFQ) := -1.0;
      Input (352, COORD_X) := -249.0;
      Input (352, COORD_Y) := +110.0;
      -- CJP is between DQQS and TRB
      Input (353, CJP) := 2.0;
      Input (353, DQQS) := -1.0;
      Input (353, TRB) := -1.0;
      Input (353, COORD_X) := 0.0;
      Input (353, COORD_Y) := 0.0;
      -- MDCCDV is between WHCR and VMGDC
      Input (354, MDCCDV) := 2.0;
      Input (354, WHCR) := -1.0;
      Input (354, VMGDC) := -1.0;
      Input (354, COORD_X) := 0.0;
      Input (354, COORD_Y) := 0.0;
      -- CVTN is between NSR and TWKNCV
      Input (355, CVTN) := 2.0;
      Input (355, NSR) := -1.0;
      Input (355, TWKNCV) := -1.0;
      Input (355, COORD_X) := 0.0;
      Input (355, COORD_Y) := 0.0;
      -- PSVR is +248,-181 from FHPRVP
      Input (356, PSVR) := 1.0;
      Input (356, FHPRVP) := -1.0;
      Input (356, COORD_X) := +248.0;
      Input (356, COORD_Y) := -181.0;
      -- VVJ is -202,+45 from PSJFWW
      Input (357, VVJ) := 1.0;
      Input (357, PSJFWW) := -1.0;
      Input (357, COORD_X) := -202.0;
      Input (357, COORD_Y) := +45.0;
      -- BG is between KDQRFN and VTPP
      Input (358, BG) := 2.0;
      Input (358, KDQRFN) := -1.0;
      Input (358, VTPP) := -1.0;
      Input (358, COORD_X) := 0.0;
      Input (358, COORD_Y) := 0.0;
      -- PQ is between PWDPHW and KKPN
      Input (359, PQ) := 2.0;
      Input (359, PWDPHW) := -1.0;
      Input (359, KKPN) := -1.0;
      Input (359, COORD_X) := 0.0;
      Input (359, COORD_Y) := 0.0;
      -- TFH is +106,+4 from NGVQ
      Input (360, TFH) := 1.0;
      Input (360, NGVQ) := -1.0;
      Input (360, COORD_X) := +106.0;
      Input (360, COORD_Y) := +4.0;
      -- MJRKQF is between DHSWHG and QJS
      Input (361, MJRKQF) := 2.0;
      Input (361, DHSWHG) := -1.0;
      Input (361, QJS) := -1.0;
      Input (361, COORD_X) := 0.0;
      Input (361, COORD_Y) := 0.0;
      -- FDF is -55,-96 from MGWBWK
      Input (362, FDF) := 1.0;
      Input (362, MGWBWK) := -1.0;
      Input (362, COORD_X) := -55.0;
      Input (362, COORD_Y) := -96.0;
      -- FNJ is between SSV and CGMSQ
      Input (363, FNJ) := 2.0;
      Input (363, SSV) := -1.0;
      Input (363, CGMSQ) := -1.0;
      Input (363, COORD_X) := 0.0;
      Input (363, COORD_Y) := 0.0;
      -- VJBWQ is between WCRG and MVWP
      Input (364, VJBWQ) := 2.0;
      Input (364, WCRG) := -1.0;
      Input (364, MVWP) := -1.0;
      Input (364, COORD_X) := 0.0;
      Input (364, COORD_Y) := 0.0;
      -- KQTPG is -26,-254 from BVDM
      Input (365, KQTPG) := 1.0;
      Input (365, BVDM) := -1.0;
      Input (365, COORD_X) := -26.0;
      Input (365, COORD_Y) := -254.0;
      -- RVHPWW is +146,-110 from KQQHW
      Input (366, RVHPWW) := 1.0;
      Input (366, KQQHW) := -1.0;
      Input (366, COORD_X) := +146.0;
      Input (366, COORD_Y) := -110.0;
      -- JTBSB is +180,-336 from WWQCW
      Input (367, JTBSB) := 1.0;
      Input (367, WWQCW) := -1.0;
      Input (367, COORD_X) := +180.0;
      Input (367, COORD_Y) := -336.0;
      -- JWKDTQ is between QGFQJ and KJHJ
      Input (368, JWKDTQ) := 2.0;
      Input (368, QGFQJ) := -1.0;
      Input (368, KJHJ) := -1.0;
      Input (368, COORD_X) := 0.0;
      Input (368, COORD_Y) := 0.0;
      -- VSDKP is +99,+264 from KJ
      Input (369, VSDKP) := 1.0;
      Input (369, KJ) := -1.0;
      Input (369, COORD_X) := +99.0;
      Input (369, COORD_Y) := +264.0;
      -- RH is between PSJHPP and GVHMQB
      Input (370, RH) := 2.0;
      Input (370, PSJHPP) := -1.0;
      Input (370, GVHMQB) := -1.0;
      Input (370, COORD_X) := 0.0;
      Input (370, COORD_Y) := 0.0;
      -- KTHR is -29,+131 from TS
      Input (371, KTHR) := 1.0;
      Input (371, TS) := -1.0;
      Input (371, COORD_X) := -29.0;
      Input (371, COORD_Y) := +131.0;
      -- RVDRRC is between MNNNW and SSV
      Input (372, RVDRRC) := 2.0;
      Input (372, MNNNW) := -1.0;
      Input (372, SSV) := -1.0;
      Input (372, COORD_X) := 0.0;
      Input (372, COORD_Y) := 0.0;
      -- VV is -173,-88 from RPM
      Input (373, VV) := 1.0;
      Input (373, RPM) := -1.0;
      Input (373, COORD_X) := -173.0;
      Input (373, COORD_Y) := -88.0;
      -- JGRBKQ is between BFBQH and WP
      Input (374, JGRBKQ) := 2.0;
      Input (374, BFBQH) := -1.0;
      Input (374, WP) := -1.0;
      Input (374, COORD_X) := 0.0;
      Input (374, COORD_Y) := 0.0;
      -- QP is +19,+158 from TT
      Input (375, QP) := 1.0;
      Input (375, TT) := -1.0;
      Input (375, COORD_X) := +19.0;
      Input (375, COORD_Y) := +158.0;
      -- VMGDC is +90,+349 from JQQST
      Input (376, VMGDC) := 1.0;
      Input (376, JQQST) := -1.0;
      Input (376, COORD_X) := +90.0;
      Input (376, COORD_Y) := +349.0;
      -- KMBPF is -10,-112 from PVNS
      Input (377, KMBPF) := 1.0;
      Input (377, PVNS) := -1.0;
      Input (377, COORD_X) := -10.0;
      Input (377, COORD_Y) := -112.0;
      -- FNPCRC is between TQRJF and KG
      Input (378, FNPCRC) := 2.0;
      Input (378, TQRJF) := -1.0;
      Input (378, KG) := -1.0;
      Input (378, COORD_X) := 0.0;
      Input (378, COORD_Y) := 0.0;
      -- NPWCD is -70,-155 from QHBSWG
      Input (379, NPWCD) := 1.0;
      Input (379, QHBSWG) := -1.0;
      Input (379, COORD_X) := -70.0;
      Input (379, COORD_Y) := -155.0;
      -- TV is between TCTSP and WBPNM
      Input (380, TV) := 2.0;
      Input (380, TCTSP) := -1.0;
      Input (380, WBPNM) := -1.0;
      Input (380, COORD_X) := 0.0;
      Input (380, COORD_Y) := 0.0;
      -- VH is -64,-100 from SHKRKG
      Input (381, VH) := 1.0;
      Input (381, SHKRKG) := -1.0;
      Input (381, COORD_X) := -64.0;
      Input (381, COORD_Y) := -100.0;
      -- NFHBR is at 12313,19063
      Input (382, NFHBR) := 1.0;
      Input (382, COORD_X) := 12313.0;
      Input (382, COORD_Y) := 19063.0;
      -- PQJFCW is -27,-274 from VSPWBT
      Input (383, PQJFCW) := 1.0;
      Input (383, VSPWBT) := -1.0;
      Input (383, COORD_X) := -27.0;
      Input (383, COORD_Y) := -274.0;
      -- FGTV is at 16643,18375
      Input (384, FGTV) := 1.0;
      Input (384, COORD_X) := 16643.0;
      Input (384, COORD_Y) := 18375.0;
      -- QRCBBM is +117,+156 from WSWJJ
      Input (385, QRCBBM) := 1.0;
      Input (385, WSWJJ) := -1.0;
      Input (385, COORD_X) := +117.0;
      Input (385, COORD_Y) := +156.0;
      -- SPBBT is at 16570,19084
      Input (386, SPBBT) := 1.0;
      Input (386, COORD_X) := 16570.0;
      Input (386, COORD_Y) := 19084.0;
      -- JFPRQ is between SJK and QBR
      Input (387, JFPRQ) := 2.0;
      Input (387, SJK) := -1.0;
      Input (387, QBR) := -1.0;
      Input (387, COORD_X) := 0.0;
      Input (387, COORD_Y) := 0.0;
      -- MSVM is +261,+174 from WSCSS
      Input (388, MSVM) := 1.0;
      Input (388, WSCSS) := -1.0;
      Input (388, COORD_X) := +261.0;
      Input (388, COORD_Y) := +174.0;
      -- JF is between VPBDKV and TCBRBH
      Input (389, JF) := 2.0;
      Input (389, VPBDKV) := -1.0;
      Input (389, TCBRBH) := -1.0;
      Input (389, COORD_X) := 0.0;
      Input (389, COORD_Y) := 0.0;
      -- CB is +194,-211 from VB
      Input (390, CB) := 1.0;
      Input (390, VB) := -1.0;
      Input (390, COORD_X) := +194.0;
      Input (390, COORD_Y) := -211.0;
      -- MMTS is between BVCB and GVFB
      Input (391, MMTS) := 2.0;
      Input (391, BVCB) := -1.0;
      Input (391, GVFB) := -1.0;
      Input (391, COORD_X) := 0.0;
      Input (391, COORD_Y) := 0.0;
      -- MPB is -336,-41 from WTGSMF
      Input (392, MPB) := 1.0;
      Input (392, WTGSMF) := -1.0;
      Input (392, COORD_X) := -336.0;
      Input (392, COORD_Y) := -41.0;
      -- MW is -68,-173 from DPPTT
      Input (393, MW) := 1.0;
      Input (393, DPPTT) := -1.0;
      Input (393, COORD_X) := -68.0;
      Input (393, COORD_Y) := -173.0;
      -- GKBHN is between WTHBFC and GBMSDV
      Input (394, GKBHN) := 2.0;
      Input (394, WTHBFC) := -1.0;
      Input (394, GBMSDV) := -1.0;
      Input (394, COORD_X) := 0.0;
      Input (394, COORD_Y) := 0.0;
      -- RGVCD is between GNWG and KWCM
      Input (395, RGVCD) := 2.0;
      Input (395, GNWG) := -1.0;
      Input (395, KWCM) := -1.0;
      Input (395, COORD_X) := 0.0;
      Input (395, COORD_Y) := 0.0;
      -- FJ is -12,+119 from MPKNKQ
      Input (396, FJ) := 1.0;
      Input (396, MPKNKQ) := -1.0;
      Input (396, COORD_X) := -12.0;
      Input (396, COORD_Y) := +119.0;
      -- JGDJSR is +259,+103 from MSW
      Input (397, JGDJSR) := 1.0;
      Input (397, MSW) := -1.0;
      Input (397, COORD_X) := +259.0;
      Input (397, COORD_Y) := +103.0;
      -- HNDHW is between NQBQBD and GKDGFK
      Input (398, HNDHW) := 2.0;
      Input (398, NQBQBD) := -1.0;
      Input (398, GKDGFK) := -1.0;
      Input (398, COORD_X) := 0.0;
      Input (398, COORD_Y) := 0.0;
      -- CWB is between KWGT and VDMG
      Input (399, CWB) := 2.0;
      Input (399, KWGT) := -1.0;
      Input (399, VDMG) := -1.0;
      Input (399, COORD_X) := 0.0;
      Input (399, COORD_Y) := 0.0;
      -- CFKBQ is +354,-103 from QD
      Input (400, CFKBQ) := 1.0;
      Input (400, QD) := -1.0;
      Input (400, COORD_X) := +354.0;
      Input (400, COORD_Y) := -103.0;
      -- CWDKK is between BK and DSBV
      Input (401, CWDKK) := 2.0;
      Input (401, BK) := -1.0;
      Input (401, DSBV) := -1.0;
      Input (401, COORD_X) := 0.0;
      Input (401, COORD_Y) := 0.0;
      -- QD is at 12835,18288
      Input (402, QD) := 1.0;
      Input (402, COORD_X) := 12835.0;
      Input (402, COORD_Y) := 18288.0;
      -- HPTWN is between VMGNKB and RRHMWB
      Input (403, HPTWN) := 2.0;
      Input (403, VMGNKB) := -1.0;
      Input (403, RRHMWB) := -1.0;
      Input (403, COORD_X) := 0.0;
      Input (403, COORD_Y) := 0.0;
      -- QHBSWG is +9,+147 from JSN
      Input (404, QHBSWG) := 1.0;
      Input (404, JSN) := -1.0;
      Input (404, COORD_X) := +9.0;
      Input (404, COORD_Y) := +147.0;
      -- TB is between WGG and TW
      Input (405, TB) := 2.0;
      Input (405, WGG) := -1.0;
      Input (405, TW) := -1.0;
      Input (405, COORD_X) := 0.0;
      Input (405, COORD_Y) := 0.0;
      -- SHMGFH is -88,+38 from QDBT
      Input (406, SHMGFH) := 1.0;
      Input (406, QDBT) := -1.0;
      Input (406, COORD_X) := -88.0;
      Input (406, COORD_Y) := +38.0;
      -- DPRJ is between BGTMGW and FBFB
      Input (407, DPRJ) := 2.0;
      Input (407, BGTMGW) := -1.0;
      Input (407, FBFB) := -1.0;
      Input (407, COORD_X) := 0.0;
      Input (407, COORD_Y) := 0.0;
      -- SD is at 15789,18957
      Input (408, SD) := 1.0;
      Input (408, COORD_X) := 15789.0;
      Input (408, COORD_Y) := 18957.0;
      -- WV is -282,+125 from TNGHPQ
      Input (409, WV) := 1.0;
      Input (409, TNGHPQ) := -1.0;
      Input (409, COORD_X) := -282.0;
      Input (409, COORD_Y) := +125.0;
      -- RQPSHK is -21,-269 from PKKM
      Input (410, RQPSHK) := 1.0;
      Input (410, PKKM) := -1.0;
      Input (410, COORD_X) := -21.0;
      Input (410, COORD_Y) := -269.0;
      -- MNNNW is between NTFMT and SMTRR
      Input (411, MNNNW) := 2.0;
      Input (411, NTFMT) := -1.0;
      Input (411, SMTRR) := -1.0;
      Input (411, COORD_X) := 0.0;
      Input (411, COORD_Y) := 0.0;
      -- NWJT is between GRS and PWDPHW
      Input (412, NWJT) := 2.0;
      Input (412, GRS) := -1.0;
      Input (412, PWDPHW) := -1.0;
      Input (412, COORD_X) := 0.0;
      Input (412, COORD_Y) := 0.0;
      -- HW is between BVCB and GVFB
      Input (413, HW) := 2.0;
      Input (413, BVCB) := -1.0;
      Input (413, GVFB) := -1.0;
      Input (413, COORD_X) := 0.0;
      Input (413, COORD_Y) := 0.0;
      -- WQDWCG is between MTGDM and RCSD
      Input (414, WQDWCG) := 2.0;
      Input (414, MTGDM) := -1.0;
      Input (414, RCSD) := -1.0;
      Input (414, COORD_X) := 0.0;
      Input (414, COORD_Y) := 0.0;
      -- WRNCQR is between KKPN and SNKMHJ
      Input (415, WRNCQR) := 2.0;
      Input (415, KKPN) := -1.0;
      Input (415, SNKMHJ) := -1.0;
      Input (415, COORD_X) := 0.0;
      Input (415, COORD_Y) := 0.0;
      -- CWNFF is +28,+98 from GFQ
      Input (416, CWNFF) := 1.0;
      Input (416, GFQ) := -1.0;
      Input (416, COORD_X) := +28.0;
      Input (416, COORD_Y) := +98.0;
      -- BMRV is at 17262,19222
      Input (417, BMRV) := 1.0;
      Input (417, COORD_X) := 17262.0;
      Input (417, COORD_Y) := 19222.0;
      -- NVW is between TTDSR and CJBSGQ
      Input (418, NVW) := 2.0;
      Input (418, TTDSR) := -1.0;
      Input (418, CJBSGQ) := -1.0;
      Input (418, COORD_X) := 0.0;
      Input (418, COORD_Y) := 0.0;
      -- CRTSVW is at 16121,18247
      Input (419, CRTSVW) := 1.0;
      Input (419, COORD_X) := 16121.0;
      Input (419, COORD_Y) := 18247.0;
      -- MVWP is between QQNM and MC
      Input (420, MVWP) := 2.0;
      Input (420, QQNM) := -1.0;
      Input (420, MC) := -1.0;
      Input (420, COORD_X) := 0.0;
      Input (420, COORD_Y) := 0.0;
      -- JB is at 12547,20085
      Input (421, JB) := 1.0;
      Input (421, COORD_X) := 12547.0;
      Input (421, COORD_Y) := 20085.0;
      -- NFP is +88,+200 from WDMS
      Input (422, NFP) := 1.0;
      Input (422, WDMS) := -1.0;
      Input (422, COORD_X) := +88.0;
      Input (422, COORD_Y) := +200.0;
      -- RVTWS is at 16984,19092
      Input (423, RVTWS) := 1.0;
      Input (423, COORD_X) := 16984.0;
      Input (423, COORD_Y) := 19092.0;
      -- GNWG is -30,-115 from HCR
      Input (424, GNWG) := 1.0;
      Input (424, HCR) := -1.0;
      Input (424, COORD_X) := -30.0;
      Input (424, COORD_Y) := -115.0;
      -- JDJTK is -139,-39 from QVC
      Input (425, JDJTK) := 1.0;
      Input (425, QVC) := -1.0;
      Input (425, COORD_X) := -139.0;
      Input (425, COORD_Y) := -39.0;
      -- WJ is between CJBSGQ and TTDSR
      Input (426, WJ) := 2.0;
      Input (426, CJBSGQ) := -1.0;
      Input (426, TTDSR) := -1.0;
      Input (426, COORD_X) := 0.0;
      Input (426, COORD_Y) := 0.0;
      -- WVVRVN is between THJMHT and NBGM
      Input (427, WVVRVN) := 2.0;
      Input (427, THJMHT) := -1.0;
      Input (427, NBGM) := -1.0;
      Input (427, COORD_X) := 0.0;
      Input (427, COORD_Y) := 0.0;
      -- CCWW is at 16338,19133
      Input (428, CCWW) := 1.0;
      Input (428, COORD_X) := 16338.0;
      Input (428, COORD_Y) := 19133.0;
      -- RBH is between BF and QCGVH
      Input (429, RBH) := 2.0;
      Input (429, BF) := -1.0;
      Input (429, QCGVH) := -1.0;
      Input (429, COORD_X) := 0.0;
      Input (429, COORD_Y) := 0.0;
      -- TK is between CCWW and WQG
      Input (430, TK) := 2.0;
      Input (430, CCWW) := -1.0;
      Input (430, WQG) := -1.0;
      Input (430, COORD_X) := 0.0;
      Input (430, COORD_Y) := 0.0;
      -- PB is between FSBJPG and MNVHFJ
      Input (431, PB) := 2.0;
      Input (431, FSBJPG) := -1.0;
      Input (431, MNVHFJ) := -1.0;
      Input (431, COORD_X) := 0.0;
      Input (431, COORD_Y) := 0.0;
      -- WSHCFK is between WDMS and HNC
      Input (432, WSHCFK) := 2.0;
      Input (432, WDMS) := -1.0;
      Input (432, HNC) := -1.0;
      Input (432, COORD_X) := 0.0;
      Input (432, COORD_Y) := 0.0;
      -- DHSWHG is +82,-103 from KMK
      Input (433, DHSWHG) := 1.0;
      Input (433, KMK) := -1.0;
      Input (433, COORD_X) := +82.0;
      Input (433, COORD_Y) := -103.0;
      -- QKGP is between FVHNNC and BMRV
      Input (434, QKGP) := 2.0;
      Input (434, FVHNNC) := -1.0;
      Input (434, BMRV) := -1.0;
      Input (434, COORD_X) := 0.0;
      Input (434, COORD_Y) := 0.0;
      -- KWBMJF is between KNQDMM and BQ
      Input (435, KWBMJF) := 2.0;
      Input (435, KNQDMM) := -1.0;
      Input (435, BQ) := -1.0;
      Input (435, COORD_X) := 0.0;
      Input (435, COORD_Y) := 0.0;
      -- RHPS is between JMWM and JCKF
      Input (436, RHPS) := 2.0;
      Input (436, JMWM) := -1.0;
      Input (436, JCKF) := -1.0;
      Input (436, COORD_X) := 0.0;
      Input (436, COORD_Y) := 0.0;
      -- WHKP is between VH and QWBD
      Input (437, WHKP) := 2.0;
      Input (437, VH) := -1.0;
      Input (437, QWBD) := -1.0;
      Input (437, COORD_X) := 0.0;
      Input (437, COORD_Y) := 0.0;
      -- KDV is at 12573,19362
      Input (438, KDV) := 1.0;
      Input (438, COORD_X) := 12573.0;
      Input (438, COORD_Y) := 19362.0;
      -- WWSDP is +204,+80 from BFQGF
      Input (439, WWSDP) := 1.0;
      Input (439, BFQGF) := -1.0;
      Input (439, COORD_X) := +204.0;
      Input (439, COORD_Y) := +80.0;
      -- FMPQPN is between SQCMHR and GH
      Input (440, FMPQPN) := 2.0;
      Input (440, SQCMHR) := -1.0;
      Input (440, GH) := -1.0;
      Input (440, COORD_X) := 0.0;
      Input (440, COORD_Y) := 0.0;
      -- NJT is +9,-96 from GJWWMQ
      Input (441, NJT) := 1.0;
      Input (441, GJWWMQ) := -1.0;
      Input (441, COORD_X) := +9.0;
      Input (441, COORD_Y) := -96.0;
      -- QHWHF is between KWGT and VDMG
      Input (442, QHWHF) := 2.0;
      Input (442, KWGT) := -1.0;
      Input (442, VDMG) := -1.0;
      Input (442, COORD_X) := 0.0;
      Input (442, COORD_Y) := 0.0;
      -- QMRPW is at 15242,18558
      Input (443, QMRPW) := 1.0;
      Input (443, COORD_X) := 15242.0;
      Input (443, COORD_Y) := 18558.0;
      -- HCQS is between MCK and WSNHG
      Input (444, HCQS) := 2.0;
      Input (444, MCK) := -1.0;
      Input (444, WSNHG) := -1.0;
      Input (444, COORD_X) := 0.0;
      Input (444, COORD_Y) := 0.0;
      -- RSC is between RCSD and MTGDM
      Input (445, RSC) := 2.0;
      Input (445, RCSD) := -1.0;
      Input (445, MTGDM) := -1.0;
      Input (445, COORD_X) := 0.0;
      Input (445, COORD_Y) := 0.0;
      -- MPPW is at 13195,19774
      Input (446, MPPW) := 1.0;
      Input (446, COORD_X) := 13195.0;
      Input (446, COORD_Y) := 19774.0;
      -- GCBW is between SDF and PSJHPP
      Input (447, GCBW) := 2.0;
      Input (447, SDF) := -1.0;
      Input (447, PSJHPP) := -1.0;
      Input (447, COORD_X) := 0.0;
      Input (447, COORD_Y) := 0.0;
      -- DM is between TKM and PQM
      Input (448, DM) := 2.0;
      Input (448, TKM) := -1.0;
      Input (448, PQM) := -1.0;
      Input (448, COORD_X) := 0.0;
      Input (448, COORD_Y) := 0.0;
      -- VW is +42,+112 from T
      Input (449, VW) := 1.0;
      Input (449, T) := -1.0;
      Input (449, COORD_X) := +42.0;
      Input (449, COORD_Y) := +112.0;
      -- NJKJPG is -11,+74 from SR
      Input (450, NJKJPG) := 1.0;
      Input (450, SR) := -1.0;
      Input (450, COORD_X) := -11.0;
      Input (450, COORD_Y) := +74.0;
      -- TMC is -119,-226 from NMCNGB
      Input (451, TMC) := 1.0;
      Input (451, NMCNGB) := -1.0;
      Input (451, COORD_X) := -119.0;
      Input (451, COORD_Y) := -226.0;
      -- BK is at 17296,19119
      Input (452, BK) := 1.0;
      Input (452, COORD_X) := 17296.0;
      Input (452, COORD_Y) := 19119.0;
      -- VFM is +62,-352 from PMD
      Input (453, VFM) := 1.0;
      Input (453, PMD) := -1.0;
      Input (453, COORD_X) := +62.0;
      Input (453, COORD_Y) := -352.0;
      -- QPBCB is between SNKMHJ and KKPN
      Input (454, QPBCB) := 2.0;
      Input (454, SNKMHJ) := -1.0;
      Input (454, KKPN) := -1.0;
      Input (454, COORD_X) := 0.0;
      Input (454, COORD_Y) := 0.0;
      -- WTHBFC is between PRSQFN and FSBN
      Input (455, WTHBFC) := 2.0;
      Input (455, PRSQFN) := -1.0;
      Input (455, FSBN) := -1.0;
      Input (455, COORD_X) := 0.0;
      Input (455, COORD_Y) := 0.0;
      -- WM is -195,-45 from GFFQCQ
      Input (456, WM) := 1.0;
      Input (456, GFFQCQ) := -1.0;
      Input (456, COORD_X) := -195.0;
      Input (456, COORD_Y) := -45.0;
      -- CSTDP is between RMPPVH and BBCNQ
      Input (457, CSTDP) := 2.0;
      Input (457, RMPPVH) := -1.0;
      Input (457, BBCNQ) := -1.0;
      Input (457, COORD_X) := 0.0;
      Input (457, COORD_Y) := 0.0;
      -- NSDMCN is between PPDBWM and CKN
      Input (458, NSDMCN) := 2.0;
      Input (458, PPDBWM) := -1.0;
      Input (458, CKN) := -1.0;
      Input (458, COORD_X) := 0.0;
      Input (458, COORD_Y) := 0.0;
      -- WJC is between VV and DNP
      Input (459, WJC) := 2.0;
      Input (459, VV) := -1.0;
      Input (459, DNP) := -1.0;
      Input (459, COORD_X) := 0.0;
      Input (459, COORD_Y) := 0.0;
      -- MDMR is between QQMR and DPF
      Input (460, MDMR) := 2.0;
      Input (460, QQMR) := -1.0;
      Input (460, DPF) := -1.0;
      Input (460, COORD_X) := 0.0;
      Input (460, COORD_Y) := 0.0;
      -- HWKH is between VKFRC and WSWJJ
      Input (461, HWKH) := 2.0;
      Input (461, VKFRC) := -1.0;
      Input (461, WSWJJ) := -1.0;
      Input (461, COORD_X) := 0.0;
      Input (461, COORD_Y) := 0.0;
      -- HTPHB is between MGWBWK and VQDVW
      Input (462, HTPHB) := 2.0;
      Input (462, MGWBWK) := -1.0;
      Input (462, VQDVW) := -1.0;
      Input (462, COORD_X) := 0.0;
      Input (462, COORD_Y) := 0.0;
      -- PNJQP is -2,-223 from PCTP
      Input (463, PNJQP) := 1.0;
      Input (463, PCTP) := -1.0;
      Input (463, COORD_X) := -2.0;
      Input (463, COORD_Y) := -223.0;
      -- NFWR is between MFNKT and FD
      Input (464, NFWR) := 2.0;
      Input (464, MFNKT) := -1.0;
      Input (464, FD) := -1.0;
      Input (464, COORD_X) := 0.0;
      Input (464, COORD_Y) := 0.0;
      -- TJJ is -75,-38 from VHR
      Input (465, TJJ) := 1.0;
      Input (465, VHR) := -1.0;
      Input (465, COORD_X) := -75.0;
      Input (465, COORD_Y) := -38.0;
      -- FMPQPN is between SQCMHR and DGQSW
      Input (466, FMPQPN) := 2.0;
      Input (466, SQCMHR) := -1.0;
      Input (466, DGQSW) := -1.0;
      Input (466, COORD_X) := 0.0;
      Input (466, COORD_Y) := 0.0;
      -- NSWG is -23,+160 from QC
      Input (467, NSWG) := 1.0;
      Input (467, QC) := -1.0;
      Input (467, COORD_X) := -23.0;
      Input (467, COORD_Y) := +160.0;
      -- C is -47,+146 from HCV
      Input (468, C) := 1.0;
      Input (468, HCV) := -1.0;
      Input (468, COORD_X) := -47.0;
      Input (468, COORD_Y) := +146.0;
      -- TRTVWQ is -72,-226 from N
      Input (469, TRTVWQ) := 1.0;
      Input (469, N) := -1.0;
      Input (469, COORD_X) := -72.0;
      Input (469, COORD_Y) := -226.0;
      -- JWJK is -258,+252 from FFMF
      Input (470, JWJK) := 1.0;
      Input (470, FFMF) := -1.0;
      Input (470, COORD_X) := -258.0;
      Input (470, COORD_Y) := +252.0;
      -- WRSKM is between CG and QMRPW
      Input (471, WRSKM) := 2.0;
      Input (471, CG) := -1.0;
      Input (471, QMRPW) := -1.0;
      Input (471, COORD_X) := 0.0;
      Input (471, COORD_Y) := 0.0;
      -- JKWCP is between NJKJPG and DMK
      Input (472, JKWCP) := 2.0;
      Input (472, NJKJPG) := -1.0;
      Input (472, DMK) := -1.0;
      Input (472, COORD_X) := 0.0;
      Input (472, COORD_Y) := 0.0;
      -- PHGRBB is +336,+41 from BQFD
      Input (473, PHGRBB) := 1.0;
      Input (473, BQFD) := -1.0;
      Input (473, COORD_X) := +336.0;
      Input (473, COORD_Y) := +41.0;
      -- SNHN is -142,+377 from HFF
      Input (474, SNHN) := 1.0;
      Input (474, HFF) := -1.0;
      Input (474, COORD_X) := -142.0;
      Input (474, COORD_Y) := +377.0;
      -- VHTH is at 16266,18442
      Input (475, VHTH) := 1.0;
      Input (475, COORD_X) := 16266.0;
      Input (475, COORD_Y) := 18442.0;
      -- RPFDR is +132,+183 from CJN
      Input (476, RPFDR) := 1.0;
      Input (476, CJN) := -1.0;
      Input (476, COORD_X) := +132.0;
      Input (476, COORD_Y) := +183.0;
      -- CWTRS is at 12750,18449
      Input (477, CWTRS) := 1.0;
      Input (477, COORD_X) := 12750.0;
      Input (477, COORD_Y) := 18449.0;
      -- DGSTMW is at 16942,19714
      Input (478, DGSTMW) := 1.0;
      Input (478, COORD_X) := 16942.0;
      Input (478, COORD_Y) := 19714.0;
      -- DQQS is between QCQQM and BHVT
      Input (479, DQQS) := 2.0;
      Input (479, QCQQM) := -1.0;
      Input (479, BHVT) := -1.0;
      Input (479, COORD_X) := 0.0;
      Input (479, COORD_Y) := 0.0;
      -- PJVJC is +129,+329 from MH
      Input (480, PJVJC) := 1.0;
      Input (480, MH) := -1.0;
      Input (480, COORD_X) := +129.0;
      Input (480, COORD_Y) := +329.0;
      -- SD is between PWM and HGHGTG
      Input (481, SD) := 2.0;
      Input (481, PWM) := -1.0;
      Input (481, HGHGTG) := -1.0;
      Input (481, COORD_X) := 0.0;
      Input (481, COORD_Y) := 0.0;
      -- PQH is at 12668,18343
      Input (482, PQH) := 1.0;
      Input (482, COORD_X) := 12668.0;
      Input (482, COORD_Y) := 18343.0;
      -- MMTS is between RFNBGV and CKDR
      Input (483, MMTS) := 2.0;
      Input (483, RFNBGV) := -1.0;
      Input (483, CKDR) := -1.0;
      Input (483, COORD_X) := 0.0;
      Input (483, COORD_Y) := 0.0;
      -- WRNNFC is +17,-130 from JMBRSF
      Input (484, WRNNFC) := 1.0;
      Input (484, JMBRSF) := -1.0;
      Input (484, COORD_X) := +17.0;
      Input (484, COORD_Y) := -130.0;
      -- MKV is +182,+79 from TWQPMG
      Input (485, MKV) := 1.0;
      Input (485, TWQPMG) := -1.0;
      Input (485, COORD_X) := +182.0;
      Input (485, COORD_Y) := +79.0;
      -- CRTF is at 15992,17817
      Input (486, CRTF) := 1.0;
      Input (486, COORD_X) := 15992.0;
      Input (486, COORD_Y) := 17817.0;
      -- WVWBJD is between QGFQJ and KJHJ
      Input (487, WVWBJD) := 2.0;
      Input (487, QGFQJ) := -1.0;
      Input (487, KJHJ) := -1.0;
      Input (487, COORD_X) := 0.0;
      Input (487, COORD_Y) := 0.0;
      -- JPMH is -229,+264 from JHFDT
      Input (488, JPMH) := 1.0;
      Input (488, JHFDT) := -1.0;
      Input (488, COORD_X) := -229.0;
      Input (488, COORD_Y) := +264.0;
      -- HTBCPQ is at 12738,18856
      Input (489, HTBCPQ) := 1.0;
      Input (489, COORD_X) := 12738.0;
      Input (489, COORD_Y) := 18856.0;
      -- PKTDJ is +96,+57 from PMBH
      Input (490, PKTDJ) := 1.0;
      Input (490, PMBH) := -1.0;
      Input (490, COORD_X) := +96.0;
      Input (490, COORD_Y) := +57.0;
      -- KJPC is between TJDGJP and FFKB
      Input (491, KJPC) := 2.0;
      Input (491, TJDGJP) := -1.0;
      Input (491, FFKB) := -1.0;
      Input (491, COORD_X) := 0.0;
      Input (491, COORD_Y) := 0.0;
      -- HGHGTG is at 15978,19048
      Input (492, HGHGTG) := 1.0;
      Input (492, COORD_X) := 15978.0;
      Input (492, COORD_Y) := 19048.0;
      -- WGRKKG is -70,+331 from WFHN
      Input (493, WGRKKG) := 1.0;
      Input (493, WFHN) := -1.0;
      Input (493, COORD_X) := -70.0;
      Input (493, COORD_Y) := +331.0;
      -- TKFPBB is -150,+28 from RSQKRN
      Input (494, TKFPBB) := 1.0;
      Input (494, RSQKRN) := -1.0;
      Input (494, COORD_X) := -150.0;
      Input (494, COORD_Y) := +28.0;
      -- DNRGKF is -100,-255 from DMJF
      Input (495, DNRGKF) := 1.0;
      Input (495, DMJF) := -1.0;
      Input (495, COORD_X) := -100.0;
      Input (495, COORD_Y) := -255.0;
      -- WTRBTS is between GKGFVJ and QF
      Input (496, WTRBTS) := 2.0;
      Input (496, GKGFVJ) := -1.0;
      Input (496, QF) := -1.0;
      Input (496, COORD_X) := 0.0;
      Input (496, COORD_Y) := 0.0;
      -- RMPPVH is between MWRQCH and TTR
      Input (497, RMPPVH) := 2.0;
      Input (497, MWRQCH) := -1.0;
      Input (497, TTR) := -1.0;
      Input (497, COORD_X) := 0.0;
      Input (497, COORD_Y) := 0.0;
      -- QDSRKF is -150,+28 from RSQKRN
      Input (498, QDSRKF) := 1.0;
      Input (498, RSQKRN) := -1.0;
      Input (498, COORD_X) := -150.0;
      Input (498, COORD_Y) := +28.0;
      -- CMWDPQ is at 16879,19520
      Input (499, CMWDPQ) := 1.0;
      Input (499, COORD_X) := 16879.0;
      Input (499, COORD_Y) := 19520.0;
      -- VJHKN is -203,-248 from CRG
      Input (500, VJHKN) := 1.0;
      Input (500, CRG) := -1.0;
      Input (500, COORD_X) := -203.0;
      Input (500, COORD_Y) := -248.0;
      -- KPCDWS is at 16649,18525
      Input (501, KPCDWS) := 1.0;
      Input (501, COORD_X) := 16649.0;
      Input (501, COORD_Y) := 18525.0;
      -- KTW is between G and JJP
      Input (502, KTW) := 2.0;
      Input (502, G) := -1.0;
      Input (502, JJP) := -1.0;
      Input (502, COORD_X) := 0.0;
      Input (502, COORD_Y) := 0.0;
      -- GDK is -110,+57 from BFBQH
      Input (503, GDK) := 1.0;
      Input (503, BFBQH) := -1.0;
      Input (503, COORD_X) := -110.0;
      Input (503, COORD_Y) := +57.0;
      -- JWR is at 12927,20339
      Input (504, JWR) := 1.0;
      Input (504, COORD_X) := 12927.0;
      Input (504, COORD_Y) := 20339.0;
      -- PSJFWW is between JSHJD and M
      Input (505, PSJFWW) := 2.0;
      Input (505, JSHJD) := -1.0;
      Input (505, M) := -1.0;
      Input (505, COORD_X) := 0.0;
      Input (505, COORD_Y) := 0.0;
      -- SPRT is -249,+110 from DJ
      Input (506, SPRT) := 1.0;
      Input (506, DJ) := -1.0;
      Input (506, COORD_X) := -249.0;
      Input (506, COORD_Y) := +110.0;
      -- H is between JWJB and KR
      Input (507, H) := 2.0;
      Input (507, JWJB) := -1.0;
      Input (507, KR) := -1.0;
      Input (507, COORD_X) := 0.0;
      Input (507, COORD_Y) := 0.0;
      -- FGKMB is between QCF and FHP
      Input (508, FGKMB) := 2.0;
      Input (508, QCF) := -1.0;
      Input (508, FHP) := -1.0;
      Input (508, COORD_X) := 0.0;
      Input (508, COORD_Y) := 0.0;
      -- KMK is at 13073,20311
      Input (509, KMK) := 1.0;
      Input (509, COORD_X) := 13073.0;
      Input (509, COORD_Y) := 20311.0;
      -- NQMB is -4,+265 from QHJ
      Input (510, NQMB) := 1.0;
      Input (510, QHJ) := -1.0;
      Input (510, COORD_X) := -4.0;
      Input (510, COORD_Y) := +265.0;
      -- FCHK is -21,+133 from MB
      Input (511, FCHK) := 1.0;
      Input (511, MB) := -1.0;
      Input (511, COORD_X) := -21.0;
      Input (511, COORD_Y) := +133.0;
      -- WWSDP is +204,+80 from HVFRTK
      Input (512, WWSDP) := 1.0;
      Input (512, HVFRTK) := -1.0;
      Input (512, COORD_X) := +204.0;
      Input (512, COORD_Y) := +80.0;
      -- HNDHW is between NQBQBD and DGSTMW
      Input (513, HNDHW) := 2.0;
      Input (513, NQBQBD) := -1.0;
      Input (513, DGSTMW) := -1.0;
      Input (513, COORD_X) := 0.0;
      Input (513, COORD_Y) := 0.0;
      -- MQGNH is between RVHGFP and BTN
      Input (514, MQGNH) := 2.0;
      Input (514, RVHGFP) := -1.0;
      Input (514, BTN) := -1.0;
      Input (514, COORD_X) := 0.0;
      Input (514, COORD_Y) := 0.0;
      -- HKKTJ is +68,+73 from DJF
      Input (515, HKKTJ) := 1.0;
      Input (515, DJF) := -1.0;
      Input (515, COORD_X) := +68.0;
      Input (515, COORD_Y) := +73.0;
      -- GPQ is between VWWP and BSSKPJ
      Input (516, GPQ) := 2.0;
      Input (516, VWWP) := -1.0;
      Input (516, BSSKPJ) := -1.0;
      Input (516, COORD_X) := 0.0;
      Input (516, COORD_Y) := 0.0;
      -- TMCG is between SKH and BNHRT
      Input (517, TMCG) := 2.0;
      Input (517, SKH) := -1.0;
      Input (517, BNHRT) := -1.0;
      Input (517, COORD_X) := 0.0;
      Input (517, COORD_Y) := 0.0;
      -- MWRQCH is -82,-89 from VWWP
      Input (518, MWRQCH) := 1.0;
      Input (518, VWWP) := -1.0;
      Input (518, COORD_X) := -82.0;
      Input (518, COORD_Y) := -89.0;
      -- VPFS is at 13248,19755
      Input (519, VPFS) := 1.0;
      Input (519, COORD_X) := 13248.0;
      Input (519, COORD_Y) := 19755.0;
      -- PJRB is between PMD and JS
      Input (520, PJRB) := 2.0;
      Input (520, PMD) := -1.0;
      Input (520, JS) := -1.0;
      Input (520, COORD_X) := 0.0;
      Input (520, COORD_Y) := 0.0;
      -- TKV is between PBWJJF and CWNFF
      Input (521, TKV) := 2.0;
      Input (521, PBWJJF) := -1.0;
      Input (521, CWNFF) := -1.0;
      Input (521, COORD_X) := 0.0;
      Input (521, COORD_Y) := 0.0;
      -- GP is between KC and PB
      Input (522, GP) := 2.0;
      Input (522, KC) := -1.0;
      Input (522, PB) := -1.0;
      Input (522, COORD_X) := 0.0;
      Input (522, COORD_Y) := 0.0;
      -- QR is +119,+138 from RD
      Input (523, QR) := 1.0;
      Input (523, RD) := -1.0;
      Input (523, COORD_X) := +119.0;
      Input (523, COORD_Y) := +138.0;
      -- BJK is between TWF and JQJ
      Input (524, BJK) := 2.0;
      Input (524, TWF) := -1.0;
      Input (524, JQJ) := -1.0;
      Input (524, COORD_X) := 0.0;
      Input (524, COORD_Y) := 0.0;
      -- CBKNP is between FMCFC and RBDR
      Input (525, CBKNP) := 2.0;
      Input (525, FMCFC) := -1.0;
      Input (525, RBDR) := -1.0;
      Input (525, COORD_X) := 0.0;
      Input (525, COORD_Y) := 0.0;
      -- MFB is between NKMM and TKK
      Input (526, MFB) := 2.0;
      Input (526, NKMM) := -1.0;
      Input (526, TKK) := -1.0;
      Input (526, COORD_X) := 0.0;
      Input (526, COORD_Y) := 0.0;
      -- JPHTTS is +138,-29 from MHQT
      Input (527, JPHTTS) := 1.0;
      Input (527, MHQT) := -1.0;
      Input (527, COORD_X) := +138.0;
      Input (527, COORD_Y) := -29.0;
      -- HNMSD is between WTGSMF and PHGRBB
      Input (528, HNMSD) := 2.0;
      Input (528, WTGSMF) := -1.0;
      Input (528, PHGRBB) := -1.0;
      Input (528, COORD_X) := 0.0;
      Input (528, COORD_Y) := 0.0;
      -- BSSKPJ is +82,+89 from TTR
      Input (529, BSSKPJ) := 1.0;
      Input (529, TTR) := -1.0;
      Input (529, COORD_X) := +82.0;
      Input (529, COORD_Y) := +89.0;
      -- CB is between FHP and QCF
      Input (530, CB) := 2.0;
      Input (530, FHP) := -1.0;
      Input (530, QCF) := -1.0;
      Input (530, COORD_X) := 0.0;
      Input (530, COORD_Y) := 0.0;
      -- RGBV is -91,-140 from WGTJH
      Input (531, RGBV) := 1.0;
      Input (531, WGTJH) := -1.0;
      Input (531, COORD_X) := -91.0;
      Input (531, COORD_Y) := -140.0;
      -- SJVF is between RFPNVB and VGDFB
      Input (532, SJVF) := 2.0;
      Input (532, RFPNVB) := -1.0;
      Input (532, VGDFB) := -1.0;
      Input (532, COORD_X) := 0.0;
      Input (532, COORD_Y) := 0.0;
      -- WHKP is between GRCV and HCR
      Input (533, WHKP) := 2.0;
      Input (533, GRCV) := -1.0;
      Input (533, HCR) := -1.0;
      Input (533, COORD_X) := 0.0;
      Input (533, COORD_Y) := 0.0;
      -- PKKM is between GW and WNVDSN
      Input (534, PKKM) := 2.0;
      Input (534, GW) := -1.0;
      Input (534, WNVDSN) := -1.0;
      Input (534, COORD_X) := 0.0;
      Input (534, COORD_Y) := 0.0;
      -- BHKD is -94,-133 from SHQD
      Input (535, BHKD) := 1.0;
      Input (535, SHQD) := -1.0;
      Input (535, COORD_X) := -94.0;
      Input (535, COORD_Y) := -133.0;
      -- JWKDTQ is -18,-91 from FS
      Input (536, JWKDTQ) := 1.0;
      Input (536, FS) := -1.0;
      Input (536, COORD_X) := -18.0;
      Input (536, COORD_Y) := -91.0;
      -- STN is at 12937,18829
      Input (537, STN) := 1.0;
      Input (537, COORD_X) := 12937.0;
      Input (537, COORD_Y) := 18829.0;
      -- CMN is at 16189,19558
      Input (538, CMN) := 1.0;
      Input (538, COORD_X) := 16189.0;
      Input (538, COORD_Y) := 19558.0;
      -- SWB is between FVHNNC and PQSTM
      Input (539, SWB) := 2.0;
      Input (539, FVHNNC) := -1.0;
      Input (539, PQSTM) := -1.0;
      Input (539, COORD_X) := 0.0;
      Input (539, COORD_Y) := 0.0;
      -- VB is at 17289,19171
      Input (540, VB) := 1.0;
      Input (540, COORD_X) := 17289.0;
      Input (540, COORD_Y) := 19171.0;
      -- MWTF is +218,+44 from DJT
      Input (541, MWTF) := 1.0;
      Input (541, DJT) := -1.0;
      Input (541, COORD_X) := +218.0;
      Input (541, COORD_Y) := +44.0;
      -- RDJTD is between GGK and RW
      Input (542, RDJTD) := 2.0;
      Input (542, GGK) := -1.0;
      Input (542, RW) := -1.0;
      Input (542, COORD_X) := 0.0;
      Input (542, COORD_Y) := 0.0;
      -- FW is between JVR and HVHRF
      Input (543, FW) := 2.0;
      Input (543, JVR) := -1.0;
      Input (543, HVHRF) := -1.0;
      Input (543, COORD_X) := 0.0;
      Input (543, COORD_Y) := 0.0;
      -- NCNK is between VJWCRR and FDF
      Input (544, NCNK) := 2.0;
      Input (544, VJWCRR) := -1.0;
      Input (544, FDF) := -1.0;
      Input (544, COORD_X) := 0.0;
      Input (544, COORD_Y) := 0.0;
      -- QW is +4,-265 from DKDD
      Input (545, QW) := 1.0;
      Input (545, DKDD) := -1.0;
      Input (545, COORD_X) := +4.0;
      Input (545, COORD_Y) := -265.0;
      -- FTD is -223,-178 from JDV
      Input (546, FTD) := 1.0;
      Input (546, JDV) := -1.0;
      Input (546, COORD_X) := -223.0;
      Input (546, COORD_Y) := -178.0;
      -- FWB is -10,+3 from MJ
      Input (547, FWB) := 1.0;
      Input (547, MJ) := -1.0;
      Input (547, COORD_X) := -10.0;
      Input (547, COORD_Y) := +3.0;
      -- FCHK is -21,+133 from GH
      Input (548, FCHK) := 1.0;
      Input (548, GH) := -1.0;
      Input (548, COORD_X) := -21.0;
      Input (548, COORD_Y) := +133.0;
      -- DFP is +125,+81 from BCKNP
      Input (549, DFP) := 1.0;
      Input (549, BCKNP) := -1.0;
      Input (549, COORD_X) := +125.0;
      Input (549, COORD_Y) := +81.0;
      -- FMCFC is +254,-207 from MRD
      Input (550, FMCFC) := 1.0;
      Input (550, MRD) := -1.0;
      Input (550, COORD_X) := +254.0;
      Input (550, COORD_Y) := -207.0;
      -- TK is between BVCRJV and WQG
      Input (551, TK) := 2.0;
      Input (551, BVCRJV) := -1.0;
      Input (551, WQG) := -1.0;
      Input (551, COORD_X) := 0.0;
      Input (551, COORD_Y) := 0.0;
      -- MFB is between NCHJ and TKK
      Input (552, MFB) := 2.0;
      Input (552, NCHJ) := -1.0;
      Input (552, TKK) := -1.0;
      Input (552, COORD_X) := 0.0;
      Input (552, COORD_Y) := 0.0;
      -- PGMT is between WKB and PPR
      Input (553, PGMT) := 2.0;
      Input (553, WKB) := -1.0;
      Input (553, PPR) := -1.0;
      Input (553, COORD_X) := 0.0;
      Input (553, COORD_Y) := 0.0;
      -- PPBTWH is -183,+189 from PQM
      Input (554, PPBTWH) := 1.0;
      Input (554, PQM) := -1.0;
      Input (554, COORD_X) := -183.0;
      Input (554, COORD_Y) := +189.0;
      -- FWQW is between NQMB and DKDD
      Input (555, FWQW) := 2.0;
      Input (555, NQMB) := -1.0;
      Input (555, DKDD) := -1.0;
      Input (555, COORD_X) := 0.0;
      Input (555, COORD_Y) := 0.0;
      -- WQDWCG is between JR and PHPCN
      Input (556, WQDWCG) := 2.0;
      Input (556, JR) := -1.0;
      Input (556, PHPCN) := -1.0;
      Input (556, COORD_X) := 0.0;
      Input (556, COORD_Y) := 0.0;
      -- KHFN is between KDV and BFR
      Input (557, KHFN) := 2.0;
      Input (557, KDV) := -1.0;
      Input (557, BFR) := -1.0;
      Input (557, COORD_X) := 0.0;
      Input (557, COORD_Y) := 0.0;
      -- TQQMFD is between SPC and GQ
      Input (558, TQQMFD) := 2.0;
      Input (558, SPC) := -1.0;
      Input (558, GQ) := -1.0;
      Input (558, COORD_X) := 0.0;
      Input (558, COORD_Y) := 0.0;
      -- JPHTTS is +138,-29 from WM
      Input (559, JPHTTS) := 1.0;
      Input (559, WM) := -1.0;
      Input (559, COORD_X) := +138.0;
      Input (559, COORD_Y) := -29.0;
      -- RHW is between JS and FGKMB
      Input (560, RHW) := 2.0;
      Input (560, JS) := -1.0;
      Input (560, FGKMB) := -1.0;
      Input (560, COORD_X) := 0.0;
      Input (560, COORD_Y) := 0.0;
      -- QJS is +67,+83 from MRHNKT
      Input (561, QJS) := 1.0;
      Input (561, MRHNKT) := -1.0;
      Input (561, COORD_X) := +67.0;
      Input (561, COORD_Y) := +83.0;
      -- QVC is between KB and NFHBR
      Input (562, QVC) := 2.0;
      Input (562, KB) := -1.0;
      Input (562, NFHBR) := -1.0;
      Input (562, COORD_X) := 0.0;
      Input (562, COORD_Y) := 0.0;
      -- TQQMFD is between CPV and HVHRF
      Input (563, TQQMFD) := 2.0;
      Input (563, CPV) := -1.0;
      Input (563, HVHRF) := -1.0;
      Input (563, COORD_X) := 0.0;
      Input (563, COORD_Y) := 0.0;
      -- TRHM is at 17589,19174
      Input (564, TRHM) := 1.0;
      Input (564, COORD_X) := 17589.0;
      Input (564, COORD_Y) := 19174.0;
      -- NJCFGJ is between NWGF and CHQ
      Input (565, NJCFGJ) := 2.0;
      Input (565, NWGF) := -1.0;
      Input (565, CHQ) := -1.0;
      Input (565, COORD_X) := 0.0;
      Input (565, COORD_Y) := 0.0;
      -- PJVJC is at 16381,18837
      Input (566, PJVJC) := 1.0;
      Input (566, COORD_X) := 16381.0;
      Input (566, COORD_Y) := 18837.0;
      -- PVJHM is +76,+8 from SB
      Input (567, PVJHM) := 1.0;
      Input (567, SB) := -1.0;
      Input (567, COORD_X) := +76.0;
      Input (567, COORD_Y) := +8.0;
      -- QHG is between DCHBPQ and P
      Input (568, QHG) := 2.0;
      Input (568, DCHBPQ) := -1.0;
      Input (568, P) := -1.0;
      Input (568, COORD_X) := 0.0;
      Input (568, COORD_Y) := 0.0;
      -- MCRB is between SDGVQJ and QHCQCQ
      Input (569, MCRB) := 2.0;
      Input (569, SDGVQJ) := -1.0;
      Input (569, QHCQCQ) := -1.0;
      Input (569, COORD_X) := 0.0;
      Input (569, COORD_Y) := 0.0;
      -- HQ is +268,+119 from BCKNP
      Input (570, HQ) := 1.0;
      Input (570, BCKNP) := -1.0;
      Input (570, COORD_X) := +268.0;
      Input (570, COORD_Y) := +119.0;
      -- BSP is between NRJSFT and MGDTD
      Input (571, BSP) := 2.0;
      Input (571, NRJSFT) := -1.0;
      Input (571, MGDTD) := -1.0;
      Input (571, COORD_X) := 0.0;
      Input (571, COORD_Y) := 0.0;
      -- TCBRBH is +145,-183 from CMN
      Input (572, TCBRBH) := 1.0;
      Input (572, CMN) := -1.0;
      Input (572, COORD_X) := +145.0;
      Input (572, COORD_Y) := -183.0;
      -- MFNKT is between NTFMT and NSWG
      Input (573, MFNKT) := 2.0;
      Input (573, NTFMT) := -1.0;
      Input (573, NSWG) := -1.0;
      Input (573, COORD_X) := 0.0;
      Input (573, COORD_Y) := 0.0;
      -- BHRVT is +143,-11 from PGM
      Input (574, BHRVT) := 1.0;
      Input (574, PGM) := -1.0;
      Input (574, COORD_X) := +143.0;
      Input (574, COORD_Y) := -11.0;
      -- MP is between JPFK and WRDGKD
      Input (575, MP) := 2.0;
      Input (575, JPFK) := -1.0;
      Input (575, WRDGKD) := -1.0;
      Input (575, COORD_X) := 0.0;
      Input (575, COORD_Y) := 0.0;
      -- NKMM is between RMPFJH and FW
      Input (576, NKMM) := 2.0;
      Input (576, RMPFJH) := -1.0;
      Input (576, FW) := -1.0;
      Input (576, COORD_X) := 0.0;
      Input (576, COORD_Y) := 0.0;
      -- SKFDS is between QKGP and QJGHV
      Input (577, SKFDS) := 2.0;
      Input (577, QKGP) := -1.0;
      Input (577, QJGHV) := -1.0;
      Input (577, COORD_X) := 0.0;
      Input (577, COORD_Y) := 0.0;
      -- BH is +186,-58 from KMM
      Input (578, BH) := 1.0;
      Input (578, KMM) := -1.0;
      Input (578, COORD_X) := +186.0;
      Input (578, COORD_Y) := -58.0;
      -- TF is between GRRPHF and GN
      Input (579, TF) := 2.0;
      Input (579, GRRPHF) := -1.0;
      Input (579, GN) := -1.0;
      Input (579, COORD_X) := 0.0;
      Input (579, COORD_Y) := 0.0;
      -- HVFRTK is between WRRR and NTGGCT
      Input (580, HVFRTK) := 2.0;
      Input (580, WRRR) := -1.0;
      Input (580, NTGGCT) := -1.0;
      Input (580, COORD_X) := 0.0;
      Input (580, COORD_Y) := 0.0;
      -- MNMB is between PGG and QCG
      Input (581, MNMB) := 2.0;
      Input (581, PGG) := -1.0;
      Input (581, QCG) := -1.0;
      Input (581, COORD_X) := 0.0;
      Input (581, COORD_Y) := 0.0;
      -- VHQ is -99,-348 from QWGPKJ
      Input (582, VHQ) := 1.0;
      Input (582, QWGPKJ) := -1.0;
      Input (582, COORD_X) := -99.0;
      Input (582, COORD_Y) := -348.0;
      -- VVKG is -272,-30 from DGQSW
      Input (583, VVKG) := 1.0;
      Input (583, DGQSW) := -1.0;
      Input (583, COORD_X) := -272.0;
      Input (583, COORD_Y) := -30.0;
      -- HPTFVQ is +45,-322 from SGKT
      Input (584, HPTFVQ) := 1.0;
      Input (584, SGKT) := -1.0;
      Input (584, COORD_X) := +45.0;
      Input (584, COORD_Y) := -322.0;
      -- CWNFF is between MPB and BQFD
      Input (585, CWNFF) := 2.0;
      Input (585, MPB) := -1.0;
      Input (585, BQFD) := -1.0;
      Input (585, COORD_X) := 0.0;
      Input (585, COORD_Y) := 0.0;
      -- QDSRKF is +106,+294 from QPRMR
      Input (586, QDSRKF) := 1.0;
      Input (586, QPRMR) := -1.0;
      Input (586, COORD_X) := +106.0;
      Input (586, COORD_Y) := +294.0;
      -- F is between WVW and GJGQSH
      Input (587, F) := 2.0;
      Input (587, WVW) := -1.0;
      Input (587, GJGQSH) := -1.0;
      Input (587, COORD_X) := 0.0;
      Input (587, COORD_Y) := 0.0;
      -- DHJMW is +83,+78 from QPFVRB
      Input (588, DHJMW) := 1.0;
      Input (588, QPFVRB) := -1.0;
      Input (588, COORD_X) := +83.0;
      Input (588, COORD_Y) := +78.0;
      -- CS is between QMJC and QRCBBM
      Input (589, CS) := 2.0;
      Input (589, QMJC) := -1.0;
      Input (589, QRCBBM) := -1.0;
      Input (589, COORD_X) := 0.0;
      Input (589, COORD_Y) := 0.0;
      -- JQC is at 16616,20123
      Input (590, JQC) := 1.0;
      Input (590, COORD_X) := 16616.0;
      Input (590, COORD_Y) := 20123.0;
      -- KPCDWS is -128,+81 from CMDJK
      Input (591, KPCDWS) := 1.0;
      Input (591, CMDJK) := -1.0;
      Input (591, COORD_X) := -128.0;
      Input (591, COORD_Y) := +81.0;
      -- BFW is +165,-360 from NRTQMN
      Input (592, BFW) := 1.0;
      Input (592, NRTQMN) := -1.0;
      Input (592, COORD_X) := +165.0;
      Input (592, COORD_Y) := -360.0;
      -- DBC is -169,+365 from DQTR
      Input (593, DBC) := 1.0;
      Input (593, DQTR) := -1.0;
      Input (593, COORD_X) := -169.0;
      Input (593, COORD_Y) := +365.0;
      -- MWSHJ is between MWD and NJKJM
      Input (594, MWSHJ) := 2.0;
      Input (594, MWD) := -1.0;
      Input (594, NJKJM) := -1.0;
      Input (594, COORD_X) := 0.0;
      Input (594, COORD_Y) := 0.0;
      -- WCRG is between BVPFC and CTPB
      Input (595, WCRG) := 2.0;
      Input (595, BVPFC) := -1.0;
      Input (595, CTPB) := -1.0;
      Input (595, COORD_X) := 0.0;
      Input (595, COORD_Y) := 0.0;
      -- SWCQPN is at 12633,18751
      Input (596, SWCQPN) := 1.0;
      Input (596, COORD_X) := 12633.0;
      Input (596, COORD_Y) := 18751.0;
      -- CMK is between VT and JFRGT
      Input (597, CMK) := 2.0;
      Input (597, VT) := -1.0;
      Input (597, JFRGT) := -1.0;
      Input (597, COORD_X) := 0.0;
      Input (597, COORD_Y) := 0.0;
      -- KJ is between MPPW and FNPCRC
      Input (598, KJ) := 2.0;
      Input (598, MPPW) := -1.0;
      Input (598, FNPCRC) := -1.0;
      Input (598, COORD_X) := 0.0;
      Input (598, COORD_Y) := 0.0;
      -- FDV is between NN and PD
      Input (599, FDV) := 2.0;
      Input (599, NN) := -1.0;
      Input (599, PD) := -1.0;
      Input (599, COORD_X) := 0.0;
      Input (599, COORD_Y) := 0.0;
      -- QNTHHT is between MGDTD and FNB
      Input (600, QNTHHT) := 2.0;
      Input (600, MGDTD) := -1.0;
      Input (600, FNB) := -1.0;
      Input (600, COORD_X) := 0.0;
      Input (600, COORD_Y) := 0.0;
      -- NH is between SCGTFB and PNS
      Input (601, NH) := 2.0;
      Input (601, SCGTFB) := -1.0;
      Input (601, PNS) := -1.0;
      Input (601, COORD_X) := 0.0;
      Input (601, COORD_Y) := 0.0;
      -- DF is between HMR and KN
      Input (602, DF) := 2.0;
      Input (602, HMR) := -1.0;
      Input (602, KN) := -1.0;
      Input (602, COORD_X) := 0.0;
      Input (602, COORD_Y) := 0.0;
      -- TF is between GRRPHF and PKND
      Input (603, TF) := 2.0;
      Input (603, GRRPHF) := -1.0;
      Input (603, PKND) := -1.0;
      Input (603, COORD_X) := 0.0;
      Input (603, COORD_Y) := 0.0;
      -- PCSP is between QQ and NQBMND
      Input (604, PCSP) := 2.0;
      Input (604, QQ) := -1.0;
      Input (604, NQBMND) := -1.0;
      Input (604, COORD_X) := 0.0;
      Input (604, COORD_Y) := 0.0;
      -- NC is -99,-352 from SCVV
      Input (605, NC) := 1.0;
      Input (605, SCVV) := -1.0;
      Input (605, COORD_X) := -99.0;
      Input (605, COORD_Y) := -352.0;
      -- VGDFB is between DKR and GRVCQW
      Input (606, VGDFB) := 2.0;
      Input (606, DKR) := -1.0;
      Input (606, GRVCQW) := -1.0;
      Input (606, COORD_X) := 0.0;
      Input (606, COORD_Y) := 0.0;
      -- QTMQ is +99,+348 from PN
      Input (607, QTMQ) := 1.0;
      Input (607, PN) := -1.0;
      Input (607, COORD_X) := +99.0;
      Input (607, COORD_Y) := +348.0;
      -- SPBBT is +14,-72 from GNG
      Input (608, SPBBT) := 1.0;
      Input (608, GNG) := -1.0;
      Input (608, COORD_X) := +14.0;
      Input (608, COORD_Y) := -72.0;
      -- G is between JWR and KPKP
      Input (609, G) := 2.0;
      Input (609, JWR) := -1.0;
      Input (609, KPKP) := -1.0;
      Input (609, COORD_X) := 0.0;
      Input (609, COORD_Y) := 0.0;
      -- JCKF is between VSDKP and HPJCPM
      Input (610, JCKF) := 2.0;
      Input (610, VSDKP) := -1.0;
      Input (610, HPJCPM) := -1.0;
      Input (610, COORD_X) := 0.0;
      Input (610, COORD_Y) := 0.0;
      -- SB is +32,+287 from QHG
      Input (611, SB) := 1.0;
      Input (611, QHG) := -1.0;
      Input (611, COORD_X) := +32.0;
      Input (611, COORD_Y) := +287.0;
      -- GHJWQ is -83,-112 from MDMK
      Input (612, GHJWQ) := 1.0;
      Input (612, MDMK) := -1.0;
      Input (612, COORD_X) := -83.0;
      Input (612, COORD_Y) := -112.0;
      -- NHFKSF is +140,+235 from VW
      Input (613, NHFKSF) := 1.0;
      Input (613, VW) := -1.0;
      Input (613, COORD_X) := +140.0;
      Input (613, COORD_Y) := +235.0;
      -- RWCJPC is -64,-170 from CMS
      Input (614, RWCJPC) := 1.0;
      Input (614, CMS) := -1.0;
      Input (614, COORD_X) := -64.0;
      Input (614, COORD_Y) := -170.0;
      -- RDJD is between VWRCSG and VQT
      Input (615, RDJD) := 2.0;
      Input (615, VWRCSG) := -1.0;
      Input (615, VQT) := -1.0;
      Input (615, COORD_X) := 0.0;
      Input (615, COORD_Y) := 0.0;
      -- MRHNKT is at 13110,20105
      Input (616, MRHNKT) := 1.0;
      Input (616, COORD_X) := 13110.0;
      Input (616, COORD_Y) := 20105.0;
      -- RSCPR is +106,+294 from QPRMR
      Input (617, RSCPR) := 1.0;
      Input (617, QPRMR) := -1.0;
      Input (617, COORD_X) := +106.0;
      Input (617, COORD_Y) := +294.0;
      -- TQSCBK is between RTQMSV and GGK
      Input (618, TQSCBK) := 2.0;
      Input (618, RTQMSV) := -1.0;
      Input (618, GGK) := -1.0;
      Input (618, COORD_X) := 0.0;
      Input (618, COORD_Y) := 0.0;
      -- TQRJF is at 12735,19762
      Input (619, TQRJF) := 1.0;
      Input (619, COORD_X) := 12735.0;
      Input (619, COORD_Y) := 19762.0;
      -- NWHW is +113,+34 from QCG
      Input (620, NWHW) := 1.0;
      Input (620, QCG) := -1.0;
      Input (620, COORD_X) := +113.0;
      Input (620, COORD_Y) := +34.0;
      -- HFMTW is between RDJ and CM
      Input (621, HFMTW) := 2.0;
      Input (621, RDJ) := -1.0;
      Input (621, CM) := -1.0;
      Input (621, COORD_X) := 0.0;
      Input (621, COORD_Y) := 0.0;
      -- SP is between KPF and PCSJFP
      Input (622, SP) := 2.0;
      Input (622, KPF) := -1.0;
      Input (622, PCSJFP) := -1.0;
      Input (622, COORD_X) := 0.0;
      Input (622, COORD_Y) := 0.0;
      -- HHTRD is +386,+318 from JBBSR
      Input (623, HHTRD) := 1.0;
      Input (623, JBBSR) := -1.0;
      Input (623, COORD_X) := +386.0;
      Input (623, COORD_Y) := +318.0;
      -- MQNQB is between DQMHF and PBD
      Input (624, MQNQB) := 2.0;
      Input (624, DQMHF) := -1.0;
      Input (624, PBD) := -1.0;
      Input (624, COORD_X) := 0.0;
      Input (624, COORD_Y) := 0.0;
      -- WFFHMK is at 17656,18647
      Input (625, WFFHMK) := 1.0;
      Input (625, COORD_X) := 17656.0;
      Input (625, COORD_Y) := 18647.0;
      -- FQQBB is +6,+236 from WK
      Input (626, FQQBB) := 1.0;
      Input (626, WK) := -1.0;
      Input (626, COORD_X) := +6.0;
      Input (626, COORD_Y) := +236.0;
      -- MDP is -167,-56 from FRTTS
      Input (627, MDP) := 1.0;
      Input (627, FRTTS) := -1.0;
      Input (627, COORD_X) := -167.0;
      Input (627, COORD_Y) := -56.0;
      -- WWQCW is between VV and QNKMT
      Input (628, WWQCW) := 2.0;
      Input (628, VV) := -1.0;
      Input (628, QNKMT) := -1.0;
      Input (628, COORD_X) := 0.0;
      Input (628, COORD_Y) := 0.0;
      -- JTCMKT is between PD and NN
      Input (629, JTCMKT) := 2.0;
      Input (629, PD) := -1.0;
      Input (629, NN) := -1.0;
      Input (629, COORD_X) := 0.0;
      Input (629, COORD_Y) := 0.0;
      -- FPQ is between FRWJVC and PPBTWH
      Input (630, FPQ) := 2.0;
      Input (630, FRWJVC) := -1.0;
      Input (630, PPBTWH) := -1.0;
      Input (630, COORD_X) := 0.0;
      Input (630, COORD_Y) := 0.0;
      -- GRVD is between SHMGFH and RWCJCB
      Input (631, GRVD) := 2.0;
      Input (631, SHMGFH) := -1.0;
      Input (631, RWCJCB) := -1.0;
      Input (631, COORD_X) := 0.0;
      Input (631, COORD_Y) := 0.0;
      -- RDJ is -1,-262 from FTH
      Input (632, RDJ) := 1.0;
      Input (632, FTH) := -1.0;
      Input (632, COORD_X) := -1.0;
      Input (632, COORD_Y) := -262.0;
      -- NCNK is at 16268,18088
      Input (633, NCNK) := 1.0;
      Input (633, COORD_X) := 16268.0;
      Input (633, COORD_Y) := 18088.0;
      -- NMJ is between PGCFJF and CMWDPQ
      Input (634, NMJ) := 2.0;
      Input (634, PGCFJF) := -1.0;
      Input (634, CMWDPQ) := -1.0;
      Input (634, COORD_X) := 0.0;
      Input (634, COORD_Y) := 0.0;
      -- NRJSFT is between VQRT and BBGMG
      Input (635, NRJSFT) := 2.0;
      Input (635, VQRT) := -1.0;
      Input (635, BBGMG) := -1.0;
      Input (635, COORD_X) := 0.0;
      Input (635, COORD_Y) := 0.0;
      -- K is between BHVT and QCQQM
      Input (636, K) := 2.0;
      Input (636, BHVT) := -1.0;
      Input (636, QCQQM) := -1.0;
      Input (636, COORD_X) := 0.0;
      Input (636, COORD_Y) := 0.0;
      -- JMSDR is +57,-94 from CNSTV
      Input (637, JMSDR) := 1.0;
      Input (637, CNSTV) := -1.0;
      Input (637, COORD_X) := +57.0;
      Input (637, COORD_Y) := -94.0;
      -- PB is between FGKMB and MJTP
      Input (638, PB) := 2.0;
      Input (638, FGKMB) := -1.0;
      Input (638, MJTP) := -1.0;
      Input (638, COORD_X) := 0.0;
      Input (638, COORD_Y) := 0.0;
      -- WWQCW is between JKRSM and CQ
      Input (639, WWQCW) := 2.0;
      Input (639, JKRSM) := -1.0;
      Input (639, CQ) := -1.0;
      Input (639, COORD_X) := 0.0;
      Input (639, COORD_Y) := 0.0;
      -- BHFV is -47,-33 from QPS
      Input (640, BHFV) := 1.0;
      Input (640, QPS) := -1.0;
      Input (640, COORD_X) := -47.0;
      Input (640, COORD_Y) := -33.0;
      -- KKVJ is +198,+242 from RCSCF
      Input (641, KKVJ) := 1.0;
      Input (641, RCSCF) := -1.0;
      Input (641, COORD_X) := +198.0;
      Input (641, COORD_Y) := +242.0;
      -- VRT is between SP and PKS
      Input (642, VRT) := 2.0;
      Input (642, SP) := -1.0;
      Input (642, PKS) := -1.0;
      Input (642, COORD_X) := 0.0;
      Input (642, COORD_Y) := 0.0;
      -- NTHP is at 17341,18837
      Input (643, NTHP) := 1.0;
      Input (643, COORD_X) := 17341.0;
      Input (643, COORD_Y) := 18837.0;
      -- GSKJJJ is -106,-4 from RTD
      Input (644, GSKJJJ) := 1.0;
      Input (644, RTD) := -1.0;
      Input (644, COORD_X) := -106.0;
      Input (644, COORD_Y) := -4.0;
      -- HPNM is -75,-0 from VJ
      Input (645, HPNM) := 1.0;
      Input (645, VJ) := -1.0;
      Input (645, COORD_X) := -75.0;
      Input (645, COORD_Y) := -0.0;
      -- TTWGT is -344,+400 from SJ
      Input (646, TTWGT) := 1.0;
      Input (646, SJ) := -1.0;
      Input (646, COORD_X) := -344.0;
      Input (646, COORD_Y) := +400.0;
      -- PFF is at 16336,19572
      Input (647, PFF) := 1.0;
      Input (647, COORD_X) := 16336.0;
      Input (647, COORD_Y) := 19572.0;
      -- RRP is between NGNMKJ and WRTHRV
      Input (648, RRP) := 2.0;
      Input (648, NGNMKJ) := -1.0;
      Input (648, WRTHRV) := -1.0;
      Input (648, COORD_X) := 0.0;
      Input (648, COORD_Y) := 0.0;
      -- MSDGNS is at 14929,18920
      Input (649, MSDGNS) := 1.0;
      Input (649, COORD_X) := 14929.0;
      Input (649, COORD_Y) := 18920.0;
      -- TR is at 17198,19014
      Input (650, TR) := 1.0;
      Input (650, COORD_X) := 17198.0;
      Input (650, COORD_Y) := 19014.0;
      -- VD is between GSKJJJ and NGVQ
      Input (651, VD) := 2.0;
      Input (651, GSKJJJ) := -1.0;
      Input (651, NGVQ) := -1.0;
      Input (651, COORD_X) := 0.0;
      Input (651, COORD_Y) := 0.0;
      -- GBGF is +82,+213 from CRMMW
      Input (652, GBGF) := 1.0;
      Input (652, CRMMW) := -1.0;
      Input (652, COORD_X) := +82.0;
      Input (652, COORD_Y) := +213.0;
      -- SCQ is +211,+158 from TRMPSK
      Input (653, SCQ) := 1.0;
      Input (653, TRMPSK) := -1.0;
      Input (653, COORD_X) := +211.0;
      Input (653, COORD_Y) := +158.0;
      -- HPTWN is between WFHN and RRHMWB
      Input (654, HPTWN) := 2.0;
      Input (654, WFHN) := -1.0;
      Input (654, RRHMWB) := -1.0;
      Input (654, COORD_X) := 0.0;
      Input (654, COORD_Y) := 0.0;
      -- GHJWQ is -83,-112 from MNMB
      Input (655, GHJWQ) := 1.0;
      Input (655, MNMB) := -1.0;
      Input (655, COORD_X) := -83.0;
      Input (655, COORD_Y) := -112.0;
      -- HH is at 16208,19870
      Input (656, HH) := 1.0;
      Input (656, COORD_X) := 16208.0;
      Input (656, COORD_Y) := 19870.0;
      -- JDV is at 13437,20477
      Input (657, JDV) := 1.0;
      Input (657, COORD_X) := 13437.0;
      Input (657, COORD_Y) := 20477.0;
      -- MB is -266,-33 from TRCW
      Input (658, MB) := 1.0;
      Input (658, TRCW) := -1.0;
      Input (658, COORD_X) := -266.0;
      Input (658, COORD_Y) := -33.0;
      -- RRCVB is at 17409,19215
      Input (659, RRCVB) := 1.0;
      Input (659, COORD_X) := 17409.0;
      Input (659, COORD_Y) := 19215.0;
      -- RH is between FWQW and GVHMQB
      Input (660, RH) := 2.0;
      Input (660, FWQW) := -1.0;
      Input (660, GVHMQB) := -1.0;
      Input (660, COORD_X) := 0.0;
      Input (660, COORD_Y) := 0.0;
      -- CK is between WDCPTD and F
      Input (661, CK) := 2.0;
      Input (661, WDCPTD) := -1.0;
      Input (661, F) := -1.0;
      Input (661, COORD_X) := 0.0;
      Input (661, COORD_Y) := 0.0;
      -- HPJCPM is at 13299,20538
      Input (662, HPJCPM) := 1.0;
      Input (662, COORD_X) := 13299.0;
      Input (662, COORD_Y) := 20538.0;
      -- TDQFQF is -98,+97 from SSHKJN
      Input (663, TDQFQF) := 1.0;
      Input (663, SSHKJN) := -1.0;
      Input (663, COORD_X) := -98.0;
      Input (663, COORD_Y) := +97.0;
      -- CKN is between BCDW and WTHR
      Input (664, CKN) := 2.0;
      Input (664, BCDW) := -1.0;
      Input (664, WTHR) := -1.0;
      Input (664, COORD_X) := 0.0;
      Input (664, COORD_Y) := 0.0;
      -- VSPWBT is between PGG and QCG
      Input (665, VSPWBT) := 2.0;
      Input (665, PGG) := -1.0;
      Input (665, QCG) := -1.0;
      Input (665, COORD_X) := 0.0;
      Input (665, COORD_Y) := 0.0;
      -- CN is -155,+212 from CFKBQ
      Input (666, CN) := 1.0;
      Input (666, CFKBQ) := -1.0;
      Input (666, COORD_X) := -155.0;
      Input (666, COORD_Y) := +212.0;
      -- KJPC is between FFKB and NBSRQJ
      Input (667, KJPC) := 2.0;
      Input (667, FFKB) := -1.0;
      Input (667, NBSRQJ) := -1.0;
      Input (667, COORD_X) := 0.0;
      Input (667, COORD_Y) := 0.0;
      -- NDQ is +90,-51 from KR
      Input (668, NDQ) := 1.0;
      Input (668, KR) := -1.0;
      Input (668, COORD_X) := +90.0;
      Input (668, COORD_Y) := -51.0;
      -- GVM is -171,+95 from GMFVRS
      Input (669, GVM) := 1.0;
      Input (669, GMFVRS) := -1.0;
      Input (669, COORD_X) := -171.0;
      Input (669, COORD_Y) := +95.0;
      -- BBGMG is -262,+62 from RW
      Input (670, BBGMG) := 1.0;
      Input (670, RW) := -1.0;
      Input (670, COORD_X) := -262.0;
      Input (670, COORD_Y) := +62.0;
      -- TTR is between GPTN and HG
      Input (671, TTR) := 2.0;
      Input (671, GPTN) := -1.0;
      Input (671, HG) := -1.0;
      Input (671, COORD_X) := 0.0;
      Input (671, COORD_Y) := 0.0;
      -- JPHTTS is +193,-138 from GCT
      Input (672, JPHTTS) := 1.0;
      Input (672, GCT) := -1.0;
      Input (672, COORD_X) := +193.0;
      Input (672, COORD_Y) := -138.0;
      -- BG is between CQ and VTPP
      Input (673, BG) := 2.0;
      Input (673, CQ) := -1.0;
      Input (673, VTPP) := -1.0;
      Input (673, COORD_X) := 0.0;
      Input (673, COORD_Y) := 0.0;
      -- NMT is at 15880,19131
      Input (674, NMT) := 1.0;
      Input (674, COORD_X) := 15880.0;
      Input (674, COORD_Y) := 19131.0;
      -- BVCRJV is +84,-70 from VWN
      Input (675, BVCRJV) := 1.0;
      Input (675, VWN) := -1.0;
      Input (675, COORD_X) := +84.0;
      Input (675, COORD_Y) := -70.0;
      -- GK is +109,+108 from WGG
      Input (676, GK) := 1.0;
      Input (676, WGG) := -1.0;
      Input (676, COORD_X) := +109.0;
      Input (676, COORD_Y) := +108.0;
      -- FSQTB is +6,-133 from K
      Input (677, FSQTB) := 1.0;
      Input (677, K) := -1.0;
      Input (677, COORD_X) := +6.0;
      Input (677, COORD_Y) := -133.0;
      -- DFDVW is -36,+101 from JWJK
      Input (678, DFDVW) := 1.0;
      Input (678, JWJK) := -1.0;
      Input (678, COORD_X) := -36.0;
      Input (678, COORD_Y) := +101.0;
      -- CP is -226,+334 from DQB
      Input (679, CP) := 1.0;
      Input (679, DQB) := -1.0;
      Input (679, COORD_X) := -226.0;
      Input (679, COORD_Y) := +334.0;
      -- JQH is -8,+319 from MRFPJ
      Input (680, JQH) := 1.0;
      Input (680, MRFPJ) := -1.0;
      Input (680, COORD_X) := -8.0;
      Input (680, COORD_Y) := +319.0;
      -- WVVRVN is -276,+297 from VMGNKB
      Input (681, WVVRVN) := 1.0;
      Input (681, VMGNKB) := -1.0;
      Input (681, COORD_X) := -276.0;
      Input (681, COORD_Y) := +297.0;
      -- GNNKW is +224,-102 from GKBHN
      Input (682, GNNKW) := 1.0;
      Input (682, GKBHN) := -1.0;
      Input (682, COORD_X) := +224.0;
      Input (682, COORD_Y) := -102.0;
      -- VRSSK is between CFGFK and RRSSNR
      Input (683, VRSSK) := 2.0;
      Input (683, CFGFK) := -1.0;
      Input (683, RRSSNR) := -1.0;
      Input (683, COORD_X) := 0.0;
      Input (683, COORD_Y) := 0.0;
      -- DPRJ is -142,+377 from HFF
      Input (684, DPRJ) := 1.0;
      Input (684, HFF) := -1.0;
      Input (684, COORD_X) := -142.0;
      Input (684, COORD_Y) := +377.0;
      -- CS is -58,-105 from PSJKDF
      Input (685, CS) := 1.0;
      Input (685, PSJKDF) := -1.0;
      Input (685, COORD_X) := -58.0;
      Input (685, COORD_Y) := -105.0;
      -- PPKD is at 12588,18614
      Input (686, PPKD) := 1.0;
      Input (686, COORD_X) := 12588.0;
      Input (686, COORD_Y) := 18614.0;
      -- BPSM is between MNVHFJ and FSBJPG
      Input (687, BPSM) := 2.0;
      Input (687, MNVHFJ) := -1.0;
      Input (687, FSBJPG) := -1.0;
      Input (687, COORD_X) := 0.0;
      Input (687, COORD_Y) := 0.0;
      -- FDCNSJ is between HWKH and PS
      Input (688, FDCNSJ) := 2.0;
      Input (688, HWKH) := -1.0;
      Input (688, PS) := -1.0;
      Input (688, COORD_X) := 0.0;
      Input (688, COORD_Y) := 0.0;
      -- VVRS is +173,+88 from DNP
      Input (689, VVRS) := 1.0;
      Input (689, DNP) := -1.0;
      Input (689, COORD_X) := +173.0;
      Input (689, COORD_Y) := +88.0;
      -- MBC is between GF and NRC
      Input (690, MBC) := 2.0;
      Input (690, GF) := -1.0;
      Input (690, NRC) := -1.0;
      Input (690, COORD_X) := 0.0;
      Input (690, COORD_Y) := 0.0;
      -- CDG is +164,-67 from FQQBB
      Input (691, CDG) := 1.0;
      Input (691, FQQBB) := -1.0;
      Input (691, COORD_X) := +164.0;
      Input (691, COORD_Y) := -67.0;
      -- NRC is between DCGK and MW
      Input (692, NRC) := 2.0;
      Input (692, DCGK) := -1.0;
      Input (692, MW) := -1.0;
      Input (692, COORD_X) := 0.0;
      Input (692, COORD_Y) := 0.0;
      -- QNCCK is between PF and VDMG
      Input (693, QNCCK) := 2.0;
      Input (693, PF) := -1.0;
      Input (693, VDMG) := -1.0;
      Input (693, COORD_X) := 0.0;
      Input (693, COORD_Y) := 0.0;
      -- GP is between RBH and KC
      Input (694, GP) := 2.0;
      Input (694, RBH) := -1.0;
      Input (694, KC) := -1.0;
      Input (694, COORD_X) := 0.0;
      Input (694, COORD_Y) := 0.0;
      -- VMJQDF is between FFMF and SNTP
      Input (695, VMJQDF) := 2.0;
      Input (695, FFMF) := -1.0;
      Input (695, SNTP) := -1.0;
      Input (695, COORD_X) := 0.0;
      Input (695, COORD_Y) := 0.0;
      -- RFNBGV is between DQMHF and PBD
      Input (696, RFNBGV) := 2.0;
      Input (696, DQMHF) := -1.0;
      Input (696, PBD) := -1.0;
      Input (696, COORD_X) := 0.0;
      Input (696, COORD_Y) := 0.0;
      -- VNRMKS is +97,+148 from RSDTKH
      Input (697, VNRMKS) := 1.0;
      Input (697, RSDTKH) := -1.0;
      Input (697, COORD_X) := +97.0;
      Input (697, COORD_Y) := +148.0;
      -- JJP is -170,+344 from KDH
      Input (698, JJP) := 1.0;
      Input (698, KDH) := -1.0;
      Input (698, COORD_X) := -170.0;
      Input (698, COORD_Y) := +344.0;
      -- PCSJFP is between HNHKFN and SHQD
      Input (699, PCSJFP) := 2.0;
      Input (699, HNHKFN) := -1.0;
      Input (699, SHQD) := -1.0;
      Input (699, COORD_X) := 0.0;
      Input (699, COORD_Y) := 0.0;
      -- TMCG is between SBQVSC and SKH
      Input (700, TMCG) := 2.0;
      Input (700, SBQVSC) := -1.0;
      Input (700, SKH) := -1.0;
      Input (700, COORD_X) := 0.0;
      Input (700, COORD_Y) := 0.0;
      -- JT is +289,-37 from JTCMKT
      Input (701, JT) := 1.0;
      Input (701, JTCMKT) := -1.0;
      Input (701, COORD_X) := +289.0;
      Input (701, COORD_Y) := -37.0;
      -- WP is +110,-57 from MPWW
      Input (702, WP) := 1.0;
      Input (702, MPWW) := -1.0;
      Input (702, COORD_X) := +110.0;
      Input (702, COORD_Y) := -57.0;
      -- TRHM is +132,+165 from QHWHF
      Input (703, TRHM) := 1.0;
      Input (703, QHWHF) := -1.0;
      Input (703, COORD_X) := +132.0;
      Input (703, COORD_Y) := +165.0;
      -- CNQKQQ is at 17628,19146
      Input (704, CNQKQQ) := 1.0;
      Input (704, COORD_X) := 17628.0;
      Input (704, COORD_Y) := 19146.0;
      -- PVP is -263,+287 from PQSTM
      Input (705, PVP) := 1.0;
      Input (705, PQSTM) := -1.0;
      Input (705, COORD_X) := -263.0;
      Input (705, COORD_Y) := +287.0;
      -- CBC is +180,+232 from VT
      Input (706, CBC) := 1.0;
      Input (706, VT) := -1.0;
      Input (706, COORD_X) := +180.0;
      Input (706, COORD_Y) := +232.0;
      -- MWTF is between NBGM and THJMHT
      Input (707, MWTF) := 2.0;
      Input (707, NBGM) := -1.0;
      Input (707, THJMHT) := -1.0;
      Input (707, COORD_X) := 0.0;
      Input (707, COORD_Y) := 0.0;
      -- VKW is between QV and KDK
      Input (708, VKW) := 2.0;
      Input (708, QV) := -1.0;
      Input (708, KDK) := -1.0;
      Input (708, COORD_X) := 0.0;
      Input (708, COORD_Y) := 0.0;
      -- SSSGFQ is -135,+105 from CF
      Input (709, SSSGFQ) := 1.0;
      Input (709, CF) := -1.0;
      Input (709, COORD_X) := -135.0;
      Input (709, COORD_Y) := +105.0;
      -- FJFGN is between RPFDR and RHPS
      Input (710, FJFGN) := 2.0;
      Input (710, RPFDR) := -1.0;
      Input (710, RHPS) := -1.0;
      Input (710, COORD_X) := 0.0;
      Input (710, COORD_Y) := 0.0;
      -- NRCGW is between CNQKQQ and BCRR
      Input (711, NRCGW) := 2.0;
      Input (711, CNQKQQ) := -1.0;
      Input (711, BCRR) := -1.0;
      Input (711, COORD_X) := 0.0;
      Input (711, COORD_Y) := 0.0;
      -- VSSQP is -45,-68 from DF
      Input (712, VSSQP) := 1.0;
      Input (712, DF) := -1.0;
      Input (712, COORD_X) := -45.0;
      Input (712, COORD_Y) := -68.0;
      -- NTJ is -112,-186 from CWB
      Input (713, NTJ) := 1.0;
      Input (713, CWB) := -1.0;
      Input (713, COORD_X) := -112.0;
      Input (713, COORD_Y) := -186.0;
      -- SMVQ is between RPSCBQ and PK
      Input (714, SMVQ) := 2.0;
      Input (714, RPSCBQ) := -1.0;
      Input (714, PK) := -1.0;
      Input (714, COORD_X) := 0.0;
      Input (714, COORD_Y) := 0.0;
      -- RNTKG is at 13330,20557
      Input (715, RNTKG) := 1.0;
      Input (715, COORD_X) := 13330.0;
      Input (715, COORD_Y) := 20557.0;
      -- DBC is -111,+144 from WJC
      Input (716, DBC) := 1.0;
      Input (716, WJC) := -1.0;
      Input (716, COORD_X) := -111.0;
      Input (716, COORD_Y) := +144.0;
      -- WGTJH is at 17866,19815
      Input (717, WGTJH) := 1.0;
      Input (717, COORD_X) := 17866.0;
      Input (717, COORD_Y) := 19815.0;
      -- SKFDS is -18,-91 from FS
      Input (718, SKFDS) := 1.0;
      Input (718, FS) := -1.0;
      Input (718, COORD_X) := -18.0;
      Input (718, COORD_Y) := -91.0;
      -- NP is -277,-142 from SPC
      Input (719, NP) := 1.0;
      Input (719, SPC) := -1.0;
      Input (719, COORD_X) := -277.0;
      Input (719, COORD_Y) := -142.0;
      -- FD is +21,-64 from TNGHPQ
      Input (720, FD) := 1.0;
      Input (720, TNGHPQ) := -1.0;
      Input (720, COORD_X) := +21.0;
      Input (720, COORD_Y) := -64.0;
      -- HKKTJ is +68,+73 from TR
      Input (721, HKKTJ) := 1.0;
      Input (721, TR) := -1.0;
      Input (721, COORD_X) := +68.0;
      Input (721, COORD_Y) := +73.0;
      -- GPK is -172,-212 from CP
      Input (722, GPK) := 1.0;
      Input (722, CP) := -1.0;
      Input (722, COORD_X) := -172.0;
      Input (722, COORD_Y) := -212.0;
      -- JRFBTR is at 16574,19362
      Input (723, JRFBTR) := 1.0;
      Input (723, COORD_X) := 16574.0;
      Input (723, COORD_Y) := 19362.0;
      -- GBGF is between SQFGQ and NDB
      Input (724, GBGF) := 2.0;
      Input (724, SQFGQ) := -1.0;
      Input (724, NDB) := -1.0;
      Input (724, COORD_X) := 0.0;
      Input (724, COORD_Y) := 0.0;
      -- BJN is +89,-22 from BB
      Input (725, BJN) := 1.0;
      Input (725, BB) := -1.0;
      Input (725, COORD_X) := +89.0;
      Input (725, COORD_Y) := -22.0;
      -- VJQMD is between BNGJN and CHHBQS
      Input (726, VJQMD) := 2.0;
      Input (726, BNGJN) := -1.0;
      Input (726, CHHBQS) := -1.0;
      Input (726, COORD_X) := 0.0;
      Input (726, COORD_Y) := 0.0;
      -- CR is between JRFBTR and HH
      Input (727, CR) := 2.0;
      Input (727, JRFBTR) := -1.0;
      Input (727, HH) := -1.0;
      Input (727, COORD_X) := 0.0;
      Input (727, COORD_Y) := 0.0;
      -- MDCCDV is -384,-112 from GCWP
      Input (728, MDCCDV) := 1.0;
      Input (728, GCWP) := -1.0;
      Input (728, COORD_X) := -384.0;
      Input (728, COORD_Y) := -112.0;
      -- FRTTS is +282,+10 from JQ
      Input (729, FRTTS) := 1.0;
      Input (729, JQ) := -1.0;
      Input (729, COORD_X) := +282.0;
      Input (729, COORD_Y) := +10.0;
      -- Q is at 13252,20114
      Input (730, Q) := 1.0;
      Input (730, COORD_X) := 13252.0;
      Input (730, COORD_Y) := 20114.0;
      -- GTBBBS is between WQRDT and HHSBDH
      Input (731, GTBBBS) := 2.0;
      Input (731, WQRDT) := -1.0;
      Input (731, HHSBDH) := -1.0;
      Input (731, COORD_X) := 0.0;
      Input (731, COORD_Y) := 0.0;
      -- RTVHW is between JDJTK and SWCQPN
      Input (732, RTVHW) := 2.0;
      Input (732, JDJTK) := -1.0;
      Input (732, SWCQPN) := -1.0;
      Input (732, COORD_X) := 0.0;
      Input (732, COORD_Y) := 0.0;
      -- BMT is -14,-20 from WRNCQR
      Input (733, BMT) := 1.0;
      Input (733, WRNCQR) := -1.0;
      Input (733, COORD_X) := -14.0;
      Input (733, COORD_Y) := -20.0;
      -- WNVDSN is -24,-100 from SJK
      Input (734, WNVDSN) := 1.0;
      Input (734, SJK) := -1.0;
      Input (734, COORD_X) := -24.0;
      Input (734, COORD_Y) := -100.0;
      -- VMJQDF is between SNTP and CFGFK
      Input (735, VMJQDF) := 2.0;
      Input (735, SNTP) := -1.0;
      Input (735, CFGFK) := -1.0;
      Input (735, COORD_X) := 0.0;
      Input (735, COORD_Y) := 0.0;
      -- WTRBTS is between QF and JQC
      Input (736, WTRBTS) := 2.0;
      Input (736, QF) := -1.0;
      Input (736, JQC) := -1.0;
      Input (736, COORD_X) := 0.0;
      Input (736, COORD_Y) := 0.0;
      -- SDGVQJ is +157,+16 from WRHF
      Input (737, SDGVQJ) := 1.0;
      Input (737, WRHF) := -1.0;
      Input (737, COORD_X) := +157.0;
      Input (737, COORD_Y) := +16.0;
      -- NTFHJ is -137,-32 from PNDC
      Input (738, NTFHJ) := 1.0;
      Input (738, PNDC) := -1.0;
      Input (738, COORD_X) := -137.0;
      Input (738, COORD_Y) := -32.0;
      -- CDG is +164,-67 from GHSDCG
      Input (739, CDG) := 1.0;
      Input (739, GHSDCG) := -1.0;
      Input (739, COORD_X) := +164.0;
      Input (739, COORD_Y) := -67.0;
      -- BFW is +165,-360 from PVP
      Input (740, BFW) := 1.0;
      Input (740, PVP) := -1.0;
      Input (740, COORD_X) := +165.0;
      Input (740, COORD_Y) := -360.0;
      -- PN is between JRBRP and RH
      Input (741, PN) := 2.0;
      Input (741, JRBRP) := -1.0;
      Input (741, RH) := -1.0;
      Input (741, COORD_X) := 0.0;
      Input (741, COORD_Y) := 0.0;
      -- WRTHRV is -99,+21 from JMVDGF
      Input (742, WRTHRV) := 1.0;
      Input (742, JMVDGF) := -1.0;
      Input (742, COORD_X) := -99.0;
      Input (742, COORD_Y) := +21.0;
      -- SDGVQJ is +158,-154 from PNVHC
      Input (743, SDGVQJ) := 1.0;
      Input (743, PNVHC) := -1.0;
      Input (743, COORD_X) := +158.0;
      Input (743, COORD_Y) := -154.0;
      -- WMCK is -93,+117 from PHKGM
      Input (744, WMCK) := 1.0;
      Input (744, PHKGM) := -1.0;
      Input (744, COORD_X) := -93.0;
      Input (744, COORD_Y) := +117.0;
      -- FKNDD is +72,-283 from TRTVWQ
      Input (745, FKNDD) := 1.0;
      Input (745, TRTVWQ) := -1.0;
      Input (745, COORD_X) := +72.0;
      Input (745, COORD_Y) := -283.0;
      -- JFJT is at 17317,19133
      Input (746, JFJT) := 1.0;
      Input (746, COORD_X) := 17317.0;
      Input (746, COORD_Y) := 19133.0;
      -- KV is -52,+57 from QMRS
      Input (747, KV) := 1.0;
      Input (747, QMRS) := -1.0;
      Input (747, COORD_X) := -52.0;
      Input (747, COORD_Y) := +57.0;
      -- PPDBWM is -108,-127 from Q
      Input (748, PPDBWM) := 1.0;
      Input (748, Q) := -1.0;
      Input (748, COORD_X) := -108.0;
      Input (748, COORD_Y) := -127.0;
      -- CPMFS is +50,-214 from HJ
      Input (749, CPMFS) := 1.0;
      Input (749, HJ) := -1.0;
      Input (749, COORD_X) := +50.0;
      Input (749, COORD_Y) := -214.0;
      -- VFM is +111,+442 from MR
      Input (750, VFM) := 1.0;
      Input (750, MR) := -1.0;
      Input (750, COORD_X) := +111.0;
      Input (750, COORD_Y) := +442.0;
      -- VHR is +43,-124 from MRFPJ
      Input (751, VHR) := 1.0;
      Input (751, MRFPJ) := -1.0;
      Input (751, COORD_X) := +43.0;
      Input (751, COORD_Y) := -124.0;
      -- GKDGFK is +6,+236 from WK
      Input (752, GKDGFK) := 1.0;
      Input (752, WK) := -1.0;
      Input (752, COORD_X) := +6.0;
      Input (752, COORD_Y) := +236.0;
      -- QBR is +24,+100 from GW
      Input (753, QBR) := 1.0;
      Input (753, GW) := -1.0;
      Input (753, COORD_X) := +24.0;
      Input (753, COORD_Y) := +100.0;
      -- KN is +336,-370 from CTPB
      Input (754, KN) := 1.0;
      Input (754, CTPB) := -1.0;
      Input (754, COORD_X) := +336.0;
      Input (754, COORD_Y) := -370.0;
      -- PKND is -64,-170 from CMS
      Input (755, PKND) := 1.0;
      Input (755, CMS) := -1.0;
      Input (755, COORD_X) := -64.0;
      Input (755, COORD_Y) := -170.0;
      -- VPBDKV is -142,-12 from GRRC
      Input (756, VPBDKV) := 1.0;
      Input (756, GRRC) := -1.0;
      Input (756, COORD_X) := -142.0;
      Input (756, COORD_Y) := -12.0;
      -- PHTF is -213,+34 from CRG
      Input (757, PHTF) := 1.0;
      Input (757, CRG) := -1.0;
      Input (757, COORD_X) := -213.0;
      Input (757, COORD_Y) := +34.0;
      -- DKF is +218,+44 from DJT
      Input (758, DKF) := 1.0;
      Input (758, DJT) := -1.0;
      Input (758, COORD_X) := +218.0;
      Input (758, COORD_Y) := +44.0;
      -- GJGQSH is between CWTRS and PQH
      Input (759, GJGQSH) := 2.0;
      Input (759, CWTRS) := -1.0;
      Input (759, PQH) := -1.0;
      Input (759, COORD_X) := 0.0;
      Input (759, COORD_Y) := 0.0;
      -- FJTHB is -248,+27 from HQRHWG
      Input (760, FJTHB) := 1.0;
      Input (760, HQRHWG) := -1.0;
      Input (760, COORD_X) := -248.0;
      Input (760, COORD_Y) := +27.0;
      -- CFMHC is -135,+17 from TCKF
      Input (761, CFMHC) := 1.0;
      Input (761, TCKF) := -1.0;
      Input (761, COORD_X) := -135.0;
      Input (761, COORD_Y) := +17.0;
      -- WVW is +254,+266 from PVJHM
      Input (762, WVW) := 1.0;
      Input (762, PVJHM) := -1.0;
      Input (762, COORD_X) := +254.0;
      Input (762, COORD_Y) := +266.0;
      -- HFMTW is between X and CM
      Input (763, HFMTW) := 2.0;
      Input (763, X) := -1.0;
      Input (763, CM) := -1.0;
      Input (763, COORD_X) := 0.0;
      Input (763, COORD_Y) := 0.0;
      -- HPTFVQ is between TWTTH and GPTN
      Input (764, HPTFVQ) := 2.0;
      Input (764, TWTTH) := -1.0;
      Input (764, GPTN) := -1.0;
      Input (764, COORD_X) := 0.0;
      Input (764, COORD_Y) := 0.0;
      -- MKQSCM is +3,+149 from QNTHHT
      Input (765, MKQSCM) := 1.0;
      Input (765, QNTHHT) := -1.0;
      Input (765, COORD_X) := +3.0;
      Input (765, COORD_Y) := +149.0;
      -- BJFPHJ is between VTV and NG
      Input (766, BJFPHJ) := 2.0;
      Input (766, VTV) := -1.0;
      Input (766, NG) := -1.0;
      Input (766, COORD_X) := 0.0;
      Input (766, COORD_Y) := 0.0;
      -- VPBDKV is between FJTHB and DPJD
      Input (767, VPBDKV) := 2.0;
      Input (767, FJTHB) := -1.0;
      Input (767, DPJD) := -1.0;
      Input (767, COORD_X) := 0.0;
      Input (767, COORD_Y) := 0.0;
      -- WRFV is between GK and FHPBQ
      Input (768, WRFV) := 2.0;
      Input (768, GK) := -1.0;
      Input (768, FHPBQ) := -1.0;
      Input (768, COORD_X) := 0.0;
      Input (768, COORD_Y) := 0.0;
      -- NBSRQJ is between CVTN and TMBTS
      Input (769, NBSRQJ) := 2.0;
      Input (769, CVTN) := -1.0;
      Input (769, TMBTS) := -1.0;
      Input (769, COORD_X) := 0.0;
      Input (769, COORD_Y) := 0.0;
      -- RWCJCB is +187,-163 from HFC
      Input (770, RWCJCB) := 1.0;
      Input (770, HFC) := -1.0;
      Input (770, COORD_X) := +187.0;
      Input (770, COORD_Y) := -163.0;
      -- PNJQP is -2,-223 from KDK
      Input (771, PNJQP) := 1.0;
      Input (771, KDK) := -1.0;
      Input (771, COORD_X) := -2.0;
      Input (771, COORD_Y) := -223.0;
      -- SJ is -11,-210 from VPFS
      Input (772, SJ) := 1.0;
      Input (772, VPFS) := -1.0;
      Input (772, COORD_X) := -11.0;
      Input (772, COORD_Y) := -210.0;
      -- PGM is between WJCWC and RBRPSB
      Input (773, PGM) := 2.0;
      Input (773, WJCWC) := -1.0;
      Input (773, RBRPSB) := -1.0;
      Input (773, COORD_X) := 0.0;
      Input (773, COORD_Y) := 0.0;
      -- RRP is -1,-262 from FTH
      Input (774, RRP) := 1.0;
      Input (774, FTH) := -1.0;
      Input (774, COORD_X) := -1.0;
      Input (774, COORD_Y) := -262.0;
      -- CRTF is -169,+365 from DQTR
      Input (775, CRTF) := 1.0;
      Input (775, DQTR) := -1.0;
      Input (775, COORD_X) := -169.0;
      Input (775, COORD_Y) := +365.0;
   end Initialize_Input;

end Aoc2026_07;