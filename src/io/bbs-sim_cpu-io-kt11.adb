--
--  Author: Brent Seidel
--  Date: 7-Jul-2025
--
--  This file is part of SimCPU.
--  SimCPU is free software: you can redistribute it and/or modify it
--  under the terms of the GNU General Public License as published by the
--  Free Software Foundation, either version 3 of the License, or (at your
--  option) any later version.
--
--  SimCPU is distributed in the hope that it will be useful, but
--  WITHOUT ANY WARRANTY; without even the implied warranty of
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General
--  Public License for more details.
--
--  You should have received a copy of the GNU General Public License along
--  with SimCPU. If not, see <https://www.gnu.org/licenses/>.
--
--  KT11 memory manager for for PDP-11
--
with Ada.Text_IO;
with Ada.Unchecked_Conversion;
with BBS.Sim_CPU.CPU.pdp11;
with BBS.Sim_CPU.CPU.pdp11.exceptions;
package body BBS.Sim_CPU.io.kt11 is
   --
   ex_250_mmu : BBS.Sim_CPU.CPU.pdp11.ex_info renames BBS.Sim_CPU.CPU.pdp11.exceptions.ex_250_mmu;
   --
--   procedure setException(self : in out kt11; except : long) is
--   begin
--      self.vector := except;
--   end;
   --
   procedure reset(self : in out kt11) is
   begin
      self.mmr0 := word_to_MMR0(0);
      self.mmr1 := 0;
      self.mmr2 := 0;
      if self.host.trace.io then
         Ada.Text_IO.Put_Line("KT11: Reset commanded by bus");
      end if;
   end;
   --
   function read(self : in out kt11; addr : addr_bus; size : bus_size; status : in out bus_stat) return data_bus is
      ret_val : word := 0;
      num     : Integer;
      config  : constant BBS.Sim_CPU.cpu.pdp11.features := BBS.Sim_CPU.cpu.pdp11.pdp11_access(self.host).getConfig;
   begin
      status := BUS_NONE;
      case size is
         when bits8 =>
            if self.host.trace.io or debug then
               Ada.Text_IO.Put("KT11: Reading byte from address " & toOct(addr));
            end if;
            case addr is
               when sid_pdr_start .. sid_pdr_end + 1 =>
                  num := Integer(addr - sid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *Supervisor I/D PDR" & Integer'Image(num));
                  end if;
                  if config.has_super then
                     null;
                  end if;
               when sd_pdr_start .. sd_pdr_end + 1 =>
                  num := Integer(addr - sd_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *Supervisor I PDR" & Integer'Image(num));
                  end if;
                  if config.has_super and config.has_ID then
                     null;
                  end if;
               when sid_par_start .. sid_par_end + 1 =>
                  num := Integer(addr - sid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *Supervisor I/D PAR" & Integer'Image(num));
                  end if;
                  if config.has_super then
                     null;
                  end if;
               when sd_par_start .. sd_par_end + 1 =>
                  num := Integer(addr - sd_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *Supervisor I PAR" & Integer'Image(num));
                  end if;
                  if config.has_super then
                     null;
                  end if;
               when kid_pdr_start .. kid_pdr_end + 1 =>
                  num := Integer(addr - kid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Kernel I/D PDR" & Integer'Image(num));
                  end if;
                  if (addr and 1) = 0 then
                     ret_val := pdr_to_word(self.kid_pdr(num)) and 16#FF#;
                  else
                     ret_val := pdr_to_word(self.kid_pdr(num))/16#100# and 16#FF#;
                  end if;
                  status := BUS_SUCC;
               when kd_pdr_start .. kd_pdr_end + 1 =>
                  num := Integer(addr - kd_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *Kernel I PDR" & Integer'Image(num));
                  end if;
                  if config.has_ID then
                     null;
                  end if;
               when kid_par_start .. kid_par_end + 1 =>
                  num := Integer(addr - kid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Kernel I/D PAR" & Integer'Image(num));
                  end if;
                  if (addr and 1) = 0 then
                     ret_val := self.kid_par(num) and 16#FF#;
                  else
                     ret_val := self.kid_par(num)/16#100# and 16#FF#;
                  end if;
                  status := BUS_SUCC;
               when kd_par_start .. kd_par_end + 1 =>
                  num := Integer(addr - kd_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *Kernel I PAR" & Integer'Image(num));
                  end if;
               when uid_pdr_start .. uid_pdr_end + 1 =>
                  num := Integer(addr - uid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *User I/D PDR" & Integer'Image(num));
                  end if;
               when ud_pdr_start .. ud_pdr_end + 1 =>
                  num := Integer(addr - ud_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *User I PDR" & Integer'Image(num));
                  end if;
                  if config.has_user then
                     if (addr and 1) = 0 then
                        ret_val := pdr_to_word(self.uid_pdr(num)) and 16#FF#;
                     else
                        ret_val := pdr_to_word(self.uid_pdr(num))/16#100# and 16#FF#;
                     end if;
                     status := BUS_SUCC;
                  end if;
               when uid_par_start .. uid_par_end + 1 =>
                  num := Integer(addr - uid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *User I/D PAR" & Integer'Image(num));
                  end if;
                  if config.has_user then
                     if (addr and 1) = 0 then
                        ret_val := self.uid_par(num) and 16#FF#;
                     else
                        ret_val := self.uid_par(num)/16#100# and 16#FF#;
                     end if;
                     status := BUS_SUCC;
                  end if;
               when ud_par_start .. ud_par_end + 1 =>
                  num := Integer(addr - ud_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *User I PAR" & Integer'Image(num));
                  end if;
               when mmr0_sr0 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" *MMR0/SR0 lsb");
                  end if;
                  ret_val := mmr0_to_word(self.mmr0) and 16#FF#;
                  status := BUS_SUCC;
               when mmr0_sr0 + 1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR0/SR0 msb");
                  end if;
                  ret_val := (mmr0_to_word(self.mmr0) and 16#FF00#)/16#100#;
                  status := BUS_SUCC;
               when mmr1_sr1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR1/SR1 lsb");
                  end if;
                  ret_val := self.mmr1 and 16#FF#;
                  status := BUS_SUCC;
               when mmr1_sr1 + 1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR1/SR1 msb");
                  end if;
                  ret_val := (self.mmr1 and 16#FF00#)/16#100#;
                  status := BUS_SUCC;
               when mmr2_sr2 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR2/SR2 lsb");
                  end if;
                  ret_val := self.mmr2 and 16#FF#;
                  status := BUS_SUCC;
               when mmr2_sr2 + 1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR2/SR2 msb");
                  end if;
                  ret_val := (self.mmr2 and 16#FF00#)/16#100#;
                  status := BUS_SUCC;
               when others =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Unknown register");
                  end if;
            end case;
         when bits16 =>
            if self.host.trace.io or debug then
               Ada.Text_IO.Put("KT11: Reading word from address " & toOct(addr));
            end if;
            case addr is
               when sid_pdr_start .. sid_pdr_end =>
                  num := Integer(addr - sid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Supervisor I/D PDR" & Integer'Image(num));
                  end if;
                  if config.has_super then
                     ret_val := PDR_to_word(self.sid_pdr(num));
                     status := BUS_SUCC;
                  end if;
               when sd_pdr_start .. sd_pdr_end =>
                  num := Integer(addr - sd_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Supervisor I PDR" & Integer'Image(num));
                  end if;
                  if config.has_super and config.has_ID then
                     ret_val := PDR_to_word(self.sd_pdr(num));
                     status := BUS_SUCC;
                  end if;
               when sid_par_start .. sid_par_end =>
                  num := Integer(addr - sid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Supervisor I/D PAR" & Integer'Image(num));
                  end if;
                  if config.has_super then
                     ret_val := self.sid_par(num);
                     status := BUS_SUCC;
                  end if;
               when sd_par_start .. sd_par_end =>
                  num := Integer(addr - sd_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Supervisor I PAR" & Integer'Image(num));
                  end if;
                  if config.has_super and config.has_ID then
                     ret_val := self.sd_par(num);
                     status := BUS_SUCC;
                  end if;
               when kid_pdr_start .. kid_pdr_end =>
                  num := Integer(addr - kid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Kernel I/D PDR" & Integer'Image(num));
                  end if;
                  ret_val := PDR_to_word(self.kid_pdr(num));
                  status := BUS_SUCC;
               when kd_pdr_start .. kd_pdr_end =>
                  num := Integer(addr - kd_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Kernel I PDR" & Integer'Image(num));
                  end if;
                  if config.has_ID then
                     ret_val := PDR_to_word(self.kd_pdr(num));
                     status := BUS_SUCC;
                  end if;
               when kid_par_start .. kid_par_end =>
                  num := Integer(addr - kid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Kernel I/D PAR" & Integer'Image(num));
                  end if;
                  ret_val := self.kid_par(num);
                  status  := BUS_SUCC;
               when kd_par_start .. kd_par_end =>
                  num := Integer(addr - kd_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Kernel D PAR" & Integer'Image(num));
                  end if;
                  if config.has_ID then
                     ret_val := self.kd_par(num);
                     status  := BUS_SUCC;
                  end if;
               when uid_pdr_start .. uid_pdr_end =>
                  num := Integer(addr - uid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" User I/D PDR" & Integer'Image(num));
                  end if;
                  if config.has_user then
                     ret_val := PDR_to_word(self.uid_pdr(num));
                     status  := BUS_SUCC;
                  end if;
               when ud_pdr_start .. ud_pdr_end =>
                  num := Integer(addr - ud_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" User D PDR" & Integer'Image(num));
                  end if;
                  if config.has_user and config.has_ID then
                     ret_val := PDR_to_word(self.ud_pdr(num));
                     status := BUS_SUCC;
                  end if;
               when uid_par_start .. uid_par_end =>
                  num := Integer(addr - uid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" User I/D PAR" & Integer'Image(num));
                  end if;
                  if config.has_user then
                     ret_val := self.uid_par(num);
                     status := BUS_SUCC;
                  end if;
               when ud_par_start .. ud_par_end =>
                  num := Integer(addr - ud_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" User I PAR" & Integer'Image(num));
                  end if;
                  if config.has_user and config.has_ID then
                     ret_val := self.ud_par(num);
                     status := BUS_SUCC;
                  end if;
               when mmr0_sr0 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR0/SR0");
                  end if;
                  ret_val := mmr0_to_word(self.mmr0);
                  status := BUS_SUCC;
               when mmr1_sr1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR1/SR1");
                  end if;
                  ret_val := self.mmr1;
                  status := BUS_SUCC;
               when mmr2_sr2 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR2/SR2");
                  end if;
                  ret_val := self.mmr2;
                  status := BUS_SUCC;
               when mmr3_sr3 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" MMR3/SR3");
                  end if;
                  ret_val := self.mmr3;
                  status := BUS_SUCC;
               when others =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put(" Unknown register");
                  end if;
            end case;
         when others =>
            ret_val := 0;
            status := BUS_NONE;
      end case;
      if self.host.trace.io or debug then
         Ada.Text_IO.Put_Line(", value " & toOct(ret_val));
      end if;
      return data_bus(ret_val);
   end;
   --
   procedure write(self : in out kt11; addr : addr_bus; data : data_bus; size : bus_size; status : in out bus_stat) is
      config : constant BBS.Sim_CPU.cpu.pdp11.features := BBS.Sim_CPU.cpu.pdp11.pdp11_access(self.host).getConfig;
      num    : Integer;
      bvalue : constant byte := byte(data and 16#FF#);
      wvalue : constant word := word(data and 16#FFFF#);
      mask18 : constant word := 16#7F0E#;
      mask22 : constant word := 16#7F0E#;  --  To be updated when 22 bit MMU is implemented
   begin
      status := BUS_NONE;
      case size is
         when bits8 =>
            if self.host.trace.io or debug then
               Ada.Text_IO.Put("KT11: Writing byte " & toOct(byte(data and 16#FF#)) & " to address " & toOct(addr));
            end if;
            case addr is
               when sid_pdr_start .. sid_pdr_end + 1 =>
                  num := Integer(addr - sid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Supervisor I/D PDR" & Integer'Image(num));
                  end if;
               when sd_pdr_start .. sd_pdr_end + 1 =>
                  num := Integer(addr - sd_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Supervisor I PDR" & Integer'Image(num));
                  end if;
               when sid_par_start .. sid_par_end + 1 =>
                  num := Integer(addr - sid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Supervisor I/D PAR" & Integer'Image(num));
                  end if;
               when sd_par_start .. sd_par_end + 1 =>
                  num := Integer(addr - sd_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Supervisor I PAR" & Integer'Image(num));
                  end if;
               when kid_pdr_start .. kid_pdr_end + 1 =>
                  num := Integer(addr - kid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" Kernel I/D PDR" & Integer'Image(num));
                  end if;
                  if (addr and 1) = 0 then
                     if config.has_mmu22 then
                        self.kid_pdr(num) := word_to_pdr(((pdr_to_word(self.kid_pdr(num)) and 16#FF00#) or (wvalue and 16#FF#)) and mask22);
                     else
                        self.kid_pdr(num) := word_to_pdr(((pdr_to_word(self.kid_pdr(num)) and 16#FF00#) or (wvalue and 16#FF#)) and mask18);
                     end if;
                  else
                     if config.has_mmu22 then
                        self.kid_pdr(num) := word_to_pdr(((pdr_to_word(self.kid_pdr(num)) and 16#FF#) or (wvalue*16#100# and 16#FF00#)) and mask22);
                     else
                        self.kid_pdr(num) := word_to_pdr(((pdr_to_word(self.kid_pdr(num)) and 16#FF#) or (wvalue*16#100# and 16#FF00#)) and mask18);
                     end if;
                  end if;
                  status := BUS_SUCC;
               when kd_pdr_start .. kd_pdr_end + 1 =>
                  num := Integer(addr - kd_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Kernel I PDR" & Integer'Image(num));
                  end if;
               when kid_par_start .. kid_par_end + 1 =>
                  num := Integer(addr - kid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" Kernel I/D PAR" & Integer'Image(num));
                  end if;
                  if (addr and 1) = 0 then
                     self.kid_par(num) := (self.kid_par(num) and 16#FF00#) or (wvalue and 16#FF#);
                  else
                     if config.has_mmu22 then
                        self.kid_par(num) := (self.kid_par(num) and 16#FF#) or (wvalue*16#100# and 16#FF00#);
                     else
                        self.kid_par(num) := (self.kid_par(num) and 16#FF#) or (wvalue*16#100# and 16#0F00#);
                     end if;
                  end if;
                  status := BUS_SUCC;
               when kd_par_start .. kd_par_end + 1 =>
                  num := Integer(addr - kd_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Kernel I PAR" & Integer'Image(num));
                  end if;
               when uid_pdr_start .. uid_pdr_end + 1 =>
                  num := Integer(addr - uid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" User I/D PDR" & Integer'Image(num));
                  end if;
                  if config.has_user then
                     if (addr and 1) = 0 then
                        if config.has_mmu22 then
                           self.uid_pdr(num) := word_to_pdr(((pdr_to_word(self.uid_pdr(num)) and 16#FF00#) or (wvalue and 16#FF#)) and mask22);
                        else
                           self.uid_pdr(num) := word_to_pdr(((pdr_to_word(self.uid_pdr(num)) and 16#FF00#) or (wvalue and 16#FF#)) and mask18);
                        end if;
                     else
                        if config.has_mmu22 then
                           self.uid_pdr(num) := word_to_pdr(((pdr_to_word(self.uid_pdr(num)) and 16#FF#) or (wvalue*16#100# and 16#FF00#)) and mask22);
                        else
                           self.uid_pdr(num) := word_to_pdr(((pdr_to_word(self.uid_pdr(num)) and 16#FF#) or (wvalue*16#100# and 16#FF00#)) and mask18);
                        end if;
                     end if;
                     status := BUS_SUCC;
                  end if;
               when ud_pdr_start .. ud_pdr_end + 1 =>
                  num := Integer(addr - ud_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *User I PDR" & Integer'Image(num));
                  end if;
               when uid_par_start .. uid_par_end + 1 =>
                  num := Integer(addr - uid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" User I/D PAR" & Integer'Image(num));
                  end if;
                  if config.has_user then
                     if (addr and 1) = 0 then
                        self.uid_par(num) := (self.uid_par(num) and 16#FF00#) or (wvalue and 16#FF#);
                     else
                        if config.has_mmu22 then
                           self.uid_par(num) := (self.uid_par(num) and 16#FF#) or (wvalue*16#100# and 16#FF00#);
                        else
                           self.kid_par(num) := (self.kid_par(num) and 16#FF#) or (wvalue*16#100# and 16#0F00#);
                        end if;
                     end if;
                     status := BUS_SUCC;
                  end if;
               when ud_par_start .. ud_par_end + 1 =>
                  num := Integer(addr - ud_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *User I PAR" & Integer'Image(num));
                  end if;
               when mmr0_sr0 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" MMR0/SR0 lsb");
                  end if;
                  self.mmr0 := word_to_mmr0((mmr0_to_word(self.mmr0) and 16#FF00#) or (wvalue and 16#FF#));
                  status := BUS_SUCC;
               when mmr0_sr0 + 1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" MMR0/SR0 msb");
                  end if;
                  self.mmr0 := word_to_mmr0((mmr0_to_word(self.mmr0) and 16#FF#) or (wvalue and 16#FF00#));
                  status := BUS_SUCC;
               when mmr1_sr1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" MMR1/SR1 lsb");
                  end if;
                  self.mmr1 := (self.mmr1 and 16#FF00#) or (wvalue and 16#FF#);
                  status := BUS_SUCC;
               when mmr1_sr1 + 1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" MMR1/SR1 msb");
                  end if;
                  self.mmr1 := (self.mmr1 and 16#FF#) or (wvalue and 16#FF00#);
                  status := BUS_SUCC;
               when mmr2_sr2 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" MMR2/SR2 lsb");
                  end if;
                  self.mmr2 := (self.mmr2 and 16#FF00#) or (wvalue and 16#FF#);
                  status := BUS_SUCC;
               when mmr2_sr2 + 1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" MMR2/SR2 msb");
                  end if;
                  self.mmr2 := (self.mmr2 and 16#FF#) or (wvalue and 16#FF00#);
                  status := BUS_SUCC;
               when others =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Unknown register");
                  end if;
            end case;
         when bits16 =>
            if self.host.trace.io or debug then
               Ada.Text_IO.Put("KT11: Writing word " & toOct(word(data and 16#FFFF#)) & " to address " & toOct(addr));
            end if;
            case addr is
               when sid_pdr_start .. sid_pdr_end =>
                  num := Integer(addr - sid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Supervisor I/D PDR" & Integer'Image(num));
                  end if;
               when sd_pdr_start .. sd_pdr_end =>
                  num := Integer(addr - sd_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Supervisor I PDR" & Integer'Image(num));
                  end if;
               when sid_par_start .. sid_par_end =>
                  num := Integer(addr - sid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Supervisor I/D PAR" & Integer'Image(num));
                  end if;
               when sd_par_start .. sd_par_end =>
                  num := Integer(addr - sd_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *Supervisor I PAR" & Integer'Image(num));
                  end if;
               when kid_pdr_start .. kid_pdr_end =>
                  num := Integer(addr - kid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" Kernel I/D PDR" & Integer'Image(num));
                  end if;
                  if config.has_mmu22 then
                     self.kid_pdr(num) := word_to_pdr(wvalue and mask22);
                  else
                     self.kid_pdr(num) := word_to_pdr(wvalue and mask18);
                  end if;
                  status := BUS_SUCC;
               when kd_pdr_start .. kd_pdr_end =>
                  num := Integer(addr - kd_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" Kernel I PDR" & Integer'Image(num));
                  end if;
                  if config.has_ID then
                     self.kd_pdr(num) := word_to_pdr(wvalue);
                     status := BUS_SUCC;
                  end if;
               when kid_par_start .. kid_par_end =>
                  num := Integer(addr - kid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" Kernel I/D PAR" & Integer'Image(num));
                  end if;
                  if config.has_mmu22 then
                     self.kid_par(num) := wvalue;
                  else
                     self.kid_par(num) := wvalue and 16#0FFF#;
                  end if;
                  status := BUS_SUCC;
               when kd_par_start .. kd_par_end =>
                  num := Integer(addr - kd_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" Kernel I PAR" & Integer'Image(num));
                  end if;
                  if config.has_ID then
                     self.kd_par(num) := wvalue;
                     status := BUS_SUCC;
                  end if;
               when uid_pdr_start .. uid_pdr_end =>
                  num := Integer(addr - uid_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" User I/D PDR" & Integer'Image(num));
                  end if;
                  if config.has_user then
                     if config.has_mmu22 then
                        self.uid_pdr(num) := word_to_pdr(wvalue and mask22);
                     else
                        self.uid_pdr(num) := word_to_pdr(wvalue and mask18);
                     end if;
                     status := BUS_SUCC;
                  end if;
               when ud_pdr_start .. ud_pdr_end =>
                  num := Integer(addr - ud_pdr_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" User I PDR" & Integer'Image(num));
                  end if;
                  if config.has_user and config.has_ID then
                     self.ud_pdr(num) := word_to_pdr(wvalue);
                     status := BUS_SUCC;
                  end if;
               when uid_par_start .. uid_par_end =>
                  num := Integer(addr - uid_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" User I/D PAR" & Integer'Image(num));
                  end if;
                  if config.has_user then
                     if config.has_mmu22 then
                        self.uid_par(num) := wvalue;
                     else
                        self.uid_par(num) := wvalue and 16#0FFF#;
                     end if;
                     status := BUS_SUCC;
                  end if;
               when ud_par_start .. ud_par_end =>
                  num := Integer(addr - ud_par_start)/2;
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" User I PAR" & Integer'Image(num));
                  end if;
                  if config.has_user and config.has_ID then
                     self.ud_par(num) := wvalue;
                     status := BUS_SUCC;
                  end if;
               when mmr0_sr0 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" MMR0/SR0");
                  end if;
                  self.mmr0 := word_to_mmr0(wvalue);
                  status := BUS_SUCC;
               when mmr1_sr1 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *MMR1/SR1");
                  end if;
                  self.mmr1 := wvalue;
                  status := BUS_SUCC;
               when mmr2_sr2 =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" *MMR2/SR2");
                  end if;
                  self.mmr2 := wvalue;
                  status := BUS_SUCC;
               when others =>
                  if self.host.trace.io or debug then
                     Ada.Text_IO.Put_Line(" Unknown register");
                  end if;
            end case;
         when others =>
            status := BUS_NONE;
      end case;
   end;
   --
   --  Perform address translation for logical bus access
   --
   --  Access control field is 3 bits of which the upper two are used by the KT11-D
   --  00x - Non resident
   --  01x - Read only
   --  10x - Illegal
   --  11x - Read/Write
   --
   --  Add checks for page length and for growing up/down
   --
   function translate(self : in out kt11; addr : addr_bus; mode : proc_mode;
                      addr_kind : addr_type; rw : Boolean; dest : Boolean) return addr_bus is
      config : constant BBS.Sim_CPU.cpu.pdp11.features := BBS.Sim_CPU.cpu.pdp11.pdp11_access(self.host).getConfig;
      num    : Integer;  --  Page number
      cpar   : addr_bus;
      cpdr   : pdr;
      taddr  : addr_bus;
   begin
      if (not self.mmr0.enable) and not (self.mmr0.maint and dest) then
         if not (self.mmr0.tabsent or self.mmr0.tlength or self.mmr0.tread) then
            self.mmr2 := BBS.Sim_CPU.cpu.pdp11.pdp11_access(self.host).get_instr_PC;
         end if;
         if addr < base_io_start then
            return addr;
         elsif addr <= base_io_end then
            return addr + (ub_io_start - base_io_start);
         else
            Ada.Text_IO.Put_Line("KT11: Address out of range for 16 bit mode.");
            return bad_addr;
         end if;
      else
         num   := Integer((addr and 16#E000#)/16#2000#);
         if not (self.mmr0.tabsent or self.mmr0.tlength or self.mmr0.tread) then
            self.mmr0.page := uint3(uint32(num) and 7);
         end if;
         taddr := addr and 16#1FFF#;
         case mode is
            when PROC_KERN =>
               cpdr := self.kid_pdr(num);
               if self.reloc_valid(cpdr, addr, rw, mode) then
                  if config.has_MMU22 then
                     cpar := addr_bus(self.kid_par(num));
                     taddr := taddr + cpar*16#40#;
                  else
                     cpar := addr_bus(self.kid_par(num) and 16#0FFF#);
                     taddr := (taddr + cpar*16#40#) and 8#777_777#;  --  Wrap for 18 bit addresses
                  end if;
                  if rw and (taddr /= mmr0_sr0) then
                     self.kid_pdr(num).w := True;
                  end if;
               else
                  Ada.Text_IO.Put_Line("KT11: Kernel translation failed for PAR/PDR" & Integer'Image(num));
                  taddr := bad_addr;
               end if;
               return taddr;
            when PROC_SUP =>
               if config.has_super then
                  null;
               else
                  Ada.Text_IO.Put_Line("KT11: Supervisor processor mode not enabled.");
                  self.host.interrupt(long(ex_250_mmu.vector) + long(ex_250_mmu.priority)*16#1_0000#);
                  if not (self.mmr0.tabsent or self.mmr0.tlength or self.mmr0.tread) then
                     self.mmr0.tabsent := True;
                     self.mmr0.tlength := True;
                  end if;
                  return bad_addr;
               end if;
            when PROC_USER =>
               if config.has_user then
                  cpdr := self.uid_pdr(num);
                  if self.reloc_valid(cpdr, addr, rw, mode) then
                     if config.has_MMU22 then
                        cpar := addr_bus(self.uid_par(num));
                        taddr := taddr + cpar*16#40#;
                     else
                        cpar := addr_bus(self.uid_par(num) and 16#0FFF#);
                        taddr := (taddr + cpar*16#40#) and 8#777_777#;  --  Wrap for 18 bit addresses
                     end if;
                     if rw and (taddr /= mmr0_sr0) then
                        self.uid_pdr(num).w := True;
                     end if;
                  else
                     Ada.Text_IO.Put_Line("KT11: User translation failed for PAR/PDR" & Integer'Image(num));
                     taddr := bad_addr;
                  end if;
                  return taddr;
               else
                  Ada.Text_IO.Put_Line("KT11: User processor mode not enabled.");
                  return bad_addr;
               end if;
            when others =>
               Ada.Text_IO.Put_Line("KT11: Unused processor mode not supported.");
               self.host.interrupt(long(ex_250_mmu.vector) + long(ex_250_mmu.priority)*16#1_0000#);
               if not (self.mmr0.tabsent or self.mmr0.tlength or self.mmr0.tread) then
                  self.mmr0.tabsent := True;
                  self.mmr0.tlength := True;
               end if;
               return bad_addr;
         end case;
         Ada.Text_IO.Put_Line("KT11: Enabling is not yet supported");
         return bad_addr;
      end if;
   end;
   --
   --  Check to see if relocation is valid.  If not, set the appropriate bits
   --  in MMR0.
   --
   function reloc_valid(self : in out kt11; cpdr : in out pdr; addr : addr_bus;
                        rw : Boolean; mode : proc_mode) return Boolean is
      block : constant byte := byte((addr and 16#1FC0#)/16#40#);
      plf   : constant byte := byte(cpdr.plf);
      lenf  : Boolean := (not cpdr.ed and (block <= plf)) or
        (cpdr.ed and (block >= plf));
   begin
      if not (self.mmr0.tabsent or self.mmr0.tlength or self.mmr0.tread) then
         self.mmr2 := BBS.Sim_CPU.cpu.pdp11.pdp11_access(self.host).get_instr_PC;
      end if;
      if ((cpdr.acf = 6) or ((cpdr.acf = 2) and not rw)) and lenf then
         return True;
      end if;
      if not (self.mmr0.tabsent or self.mmr0.tlength or self.mmr0.tread) then
         case mode is
            when PROC_KERN =>
               self.mmr0.mode := mode_kern;
            when PROC_SUP =>
               self.mmr0.mode := mode_super;
            when PROC_USER =>
               self.mmr0.mode := mode_user;
            when others =>
               self.mmr0.mode := mode_unused;
         end case;
         self.mmr0.page := uint3((addr and 16#E000#)/16#2000#);
         if (cpdr.acf = 0) or (cpdr.acf = 1) or (cpdr.acf = 4) or (cpdr.acf = 5) then
            Ada.Text_IO.Put_Line("KT11: " & proc_mode'Image(mode) & " Page not resident failure addr " & toOct(addr));
            self.mmr0.tabsent := True;
         end if;
         if not lenf then
            Ada.Text_IO.Put_Line("KT11: " & proc_mode'Image(mode) & " Page length failure addr " & toOct(addr) &
                                 ", block " & toOct(word(block)) & ", PLF " &
                                 toOct(byte(cpdr.plf)) & ", expansion " & Boolean'Image(cpdr.ed));
            self.mmr0.tlength := True;
         end if;
         if rw and ((cpdr.acf = 2) or (cpdr.acf = 3)) then
            Ada.Text_IO.Put_Line("KT11: " & proc_mode'Image(mode) & " Page read only failure addr " & toOct(addr));
            self.mmr0.tread   := True;
         end if;
      end if;
      Ada.Text_IO.Put_Line("KT11: " & proc_mode'Image(mode) & " Relocation failed MMR0: " & toOct(MMR0_to_word(self.mmr0)) &
                             ", PDR: " & toOct(PDR_to_word(cpdr)) & ", Page " &
                          Integer'Image(Integer((addr and 16#E000#)/16#2000#)));
      self.dump_reg;
      self.host.interrupt(long(ex_250_mmu.vector) + long(ex_250_mmu.priority)*16#1_0000#);
      return False;
   end;
   --
   --  Check processor mode if MMU is enabled.
   --
   procedure check_mode(self : in out kt11; mode : uint2; addr : word) is
   begin
      if self.mmr0.enable then
         if not (self.mmr0.tabsent or self.mmr0.tlength or self.mmr0.tread) then
            self.mmr0 := word_to_MMR0(0);
            self.mmr0.tabsent := True;
            self.mmr0.mode := mode;
            self.mmr0.page := 1;
            self.mmr0.enable := True;
            self.mmr2 := addr;
            self.host.interrupt(long(ex_250_mmu.vector) + long(ex_250_mmu.priority)*16#1_0000#);
         end if;
      end if;
   end;
   --
   --  Print Kernel and User PARs and PDRs and other registers as needed for debugging
   --
   procedure dump_reg(self : in out kt11) is
   begin
      for i in 0 .. 7 loop
         Ada.Text_IO.Put_Line("KT11: User page " & Integer'Image(i) & " PDR is " & toOct(PDR_to_word(self.uid_pdr(i))) &
                                " PAR " & Integer'Image(i) & " is " & toOct(self.uid_par(i)));
      end loop;
      for i in 0 .. 7 loop
         Ada.Text_IO.Put_Line("KT11: Kernel page " & Integer'Image(i) & " PDR is " & toOct(PDR_to_word(self.kid_pdr(i))) &
                                " PAR " & Integer'Image(i) & " is " & toOct(self.kid_par(i)));
      end loop;
   end;
   --
begin
   devs.append((title'Access, desc'Access));
end;
