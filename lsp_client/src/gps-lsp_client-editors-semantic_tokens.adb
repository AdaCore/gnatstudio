------------------------------------------------------------------------------
--                               GNAT Studio                                --
--                                                                          --
--                        Copyright (C) 2019-2026, AdaCore                  --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
------------------------------------------------------------------------------

with Ada.Characters;
with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Vectors;
with Ada.Strings.Unbounded;

with Interfaces;

with GNATCOLL.Traces; use GNATCOLL.Traces;
with GNATCOLL.Xref;
with GNATCOLL.Utils;

with Glib.Main; use Glib.Main;
with Glib.Values;

with Gtk.Handlers;
with Gtk.Label;
with Gtk.Separator;

with VSS.String_Vectors;
with VSS.Strings.Conversions;

with GPS.Kernel.Hooks;   use GPS.Kernel.Hooks;
with GPS.Kernel.Modules; use GPS.Kernel.Modules;
with GPS.Kernel.Preferences;
with GPS.Kernel.Style_Manager;
with GPS.Editors;        use GPS.Editors;

with LSP.Constants;
with LSP.Enumerations; use LSP.Enumerations;

with GPS.LSP_Module;
with GPS.LSP_Client.Language_Servers;
with GPS.LSP_Client.Requests; use GPS.LSP_Client.Requests;

with GPS.LSP_Client.Requests.SemanticTokens_Full;
with GPS.LSP_Client.Requests.SemanticTokens_Range;

package body GPS.LSP_Client.Editors.Semantic_Tokens is

   Me : constant Trace_Handle := Create ("GPS.LSP.SEMANTIC_TOKENS", On);

   LSP_Deprecated_Style_Name : constant String := "deprecated";
   --  Used as a deprecated style name

   Semantic_Tooltip_Box_Name : constant String := "Semantic_Box_Tooltip";
   --  Used as a name for semantic box in tooltip

   --------------------
   -- Hooks_Function --
   --------------------

   type On_File_Edited_Or_Reloaded is new File_Hooks_Function with null record;
   overriding
   procedure Execute
     (Self   : On_File_Edited_Or_Reloaded;
      Kernel : not null access Kernel_Handle_Record'Class;
      File   : Virtual_File);
   --  Used to highlight code.

   type On_Highlight_Range is new Highlight_Hooks_Function with null record;
   overriding
   procedure Execute
     (Self      : On_Highlight_Range;
      Kernel    : not null access GPS.Kernel.Kernel_Handle_Record'Class;
      File      : GNATCOLL.VFS.Virtual_File;
      From_Line : Integer;
      To_Line   : Integer);
   --  Highlight piece of code between From_Line and To_Line in a buffer
   --  corresponding to given File.

   type On_Clear_Highlighting is new File_Hooks_Function with null record;
   overriding
   procedure Execute
     (Self   : On_Clear_Highlighting;
      Kernel : not null access GPS.Kernel.Kernel_Handle_Record'Class;
      File   : GNATCOLL.VFS.Virtual_File);
   --  Clear highlighting styles for the given file

   Modifiers_Priorities : constant array (SemanticTokenModifiers) of Natural :=
     (documentation   => 2,
      globalVariable  => 1,
      localVariable   => 1,
      dispatchingCall => 1,
      others          => 0);
   --  Define priorities for the semantic tokens modifiers

   --------------------------------------
   -- Semantic_Tokens_Module_ID_Record --
   --------------------------------------

   type Request_Data is record
      File : GNATCOLL.VFS.Virtual_File;
      From : Integer := 0;
      To   : Integer := 0;
   end record;

   type Result_Type is record
      Request : Request_Data;
      Data    : LSP.Structures.Natural_Vector;
   end record;
   --  Store result data

   package Request_Data_Vectors is new
     Ada.Containers.Indefinite_Vectors (Positive, Request_Data);

   package Result_Vectors is new
     Ada.Containers.Indefinite_Vectors (Positive, Result_Type);

   type Semantic_Tokens_Module_ID_Record is new Module_ID_Record with record
      Postponed : Request_Data_Vectors.Vector;
      --  Store requests data that did not send

      Data : Result_Vectors.Vector;
      --  To store results

      Idle_ID : Glib.Main.G_Source_Id := Glib.Main.No_Source_Id;
      --  To store Idle id

      --  Indexes that are used for parsing results
      Index     : Positive := 1;
      Prev_Line : Positive := 1;
      Prev_Char : Basic_Types.Visible_Column_Type := 1;
   end record;

   overriding
   procedure Destroy (Id : in out Semantic_Tokens_Module_ID_Record);

   type Semantic_Tokens_Module_ID is
     access all Semantic_Tokens_Module_ID_Record'Class;

   -------------
   -- Destroy --
   -------------

   overriding
   procedure Destroy (Id : in out Semantic_Tokens_Module_ID_Record) is
   begin
      Id.Postponed.Clear;
      Id.Data.Clear;

      if Id.Idle_ID /= Glib.Main.No_Source_Id then
         Remove (Id.Idle_ID);
         Id.Idle_ID := Glib.Main.No_Source_Id;
      end if;
   end Destroy;

   ---------------------------------
   -- SemanticTokens_Full_Request --
   ---------------------------------

   type SemanticTokens_Full_Request is
     new GPS
          .LSP_Client
          .Requests
          .SemanticTokens_Full
          .Abstract_SemanticTokens_Full_Request
   with null record;

   overriding
   procedure On_Result_Message
     (Self   : in out SemanticTokens_Full_Request;
      Result : LSP.Structures.SemanticTokens_Or_Null);

   overriding
   procedure On_Error_Message
     (Self    : in out SemanticTokens_Full_Request;
      Code    : LSP.Enumerations.ErrorCodes;
      Message : VSS.Strings.Virtual_String);

   ----------------------------------
   -- SemanticTokens_Range_Request --
   ----------------------------------

   type SemanticTokens_Range_Request is
     new GPS
          .LSP_Client
          .Requests
          .SemanticTokens_Range
          .Abstract_SemanticTokens_Range_Request
   with record
      Vbox_Destroyed_Handler_ID : Gtk.Handlers.Handler_Id;
      --  Handler ID waiting for tooltip's box destruction
      Vbox                      : Gtk_Vbox;
      --  Vbox in tooltip that displays semantic information
      Column                    : Basic_Types.Visible_Column_Type := 0;
      --  Column in editor where tooltip is triggered
   end record;
   type SemanticTokens_Range_Request_Access is
     access all SemanticTokens_Range_Request'Class;

   overriding
   procedure On_Result_Message
     (Self   : in out SemanticTokens_Range_Request;
      Result : LSP.Structures.SemanticTokens_Or_Null);

   overriding
   procedure On_Error_Message
     (Self    : in out SemanticTokens_Range_Request;
      Code    : LSP.Enumerations.ErrorCodes;
      Message : VSS.Strings.Virtual_String);

   overriding
   procedure On_Rejected
     (Self : in out SemanticTokens_Range_Request; Reason : Reject_Reason);

   package Tooltip_Destroyed_Callback is new
     Gtk.Handlers.User_Callback
       (Widget_Type => Gtk_Widget_Record,
        User_Type   => SemanticTokens_Range_Request_Access);

   procedure On_Tooltip_Destroyed
     (Widget    : access Gtk_Widget_Record'Class;
      Params    : Glib.Values.GValues;
      User_Data : SemanticTokens_Range_Request_Access);
   pragma Warnings (Off, On_Tooltip_Destroyed);
   --  Called when the tooltip that shows the current semantic token gets
   --  destroyed while waiting for the request result.

   procedure Clear_Indexes;
   --  Clear module indexes to start parsing results from the beginning

   function On_Idle return Boolean;
   --  Called on Idle to parse results

   procedure Remove_Highlighting_On_Lines
     (Buffer : GPS.Editors.Editor_Buffer'Class; From : Integer; To : Integer);
   --  Remove highlighting from the buffer

   function Get_Style_Name
     (T : LSP.Enumerations.SemanticTokenTypes) return String;
   --  Convert SemanticTokenTypes to the style name. Returns empty string if
   --  corresponding style name does not exist.

   function Get_Style
     (Token_Type      : Natural;
      Token_Modifiers : Natural;
      Legend          : LSP.Structures.SemanticTokensLegend) return String;
   --  Convert Token_Type to the style name. Returns empty string if
   --  corresponding style name does not exist.

   function Get_SemanticTokens_Legend
     (Server : GPS.LSP_Client.Language_Servers.Language_Server_Access)
      return SemanticTokensLegend;
   --  Return SemanticTokensLegend for the given language server, or empty
   --  legend if server is null or does not support semantic tokens.

   type Modifiers_Array is array (Natural range <>) of SemanticTokenModifiers;
   Empty_Modifiers_Array : Modifiers_Array (1 .. 0);

   function Check_Style_Name
     (Name : String; Modifiers : Modifiers_Array) return String;
   --  Returns empty string if style name does not exist.

   procedure Send_Request
     (Kernel  : not null access Kernel_Handle_Record'Class;
      Data    : Request_Data;
      Request : out GPS.LSP_Client.Requests.Request_Access;
      Is_Sent : out Boolean);
   --  Send full or range request based on the Data
   --  Is_Sent set to true when the request is successfully sent
   --  Request is the created request when Is_Set=True

   procedure Store_Request (Data : Request_Data);
   --  Store postponed request for resending in future

   Module : Semantic_Tokens_Module_ID;

   Max_Count_On_Idle : constant := 50000; -- 1000(items) * 5(length)
   --  Maximum tokens parsed in one Idle cycle

   Styles_To_Clear : constant array (1 .. 14) of SemanticTokenTypes :=
     (1  => namespace,
      2  => class,
      3  => enum,
      4  => an_interface,
      5  => struct,
      6  => typeParameter,
      7  => parameter,
      8  => variable,
      9  => property,
      10 => enumMember,
      11 => a_function,
      12 => modifier,
      13 => operator,
      14 => decorator);
   --  Styles that should be removed before applying new highliting

   ----------------------
   -- Check_Style_Name --
   ----------------------

   function Check_Style_Name
     (Name : String; Modifiers : Modifiers_Array) return String
   is
      use Ada.Strings.Unbounded;
      use Interfaces;
      use GPS.Kernel.Style_Manager;

      function Mask_Name (Value : String) return String;
      --  mask reserved Ada names

      function Check (Value : String) return String;
      --  checks if we have such style

      function Get_Modifiers (Modifiers : Modifiers_Array) return String;
      --  convert modificators to style suffix

      Manager : constant Style_Manager_Access :=
        Get_Style_Manager (Module.Get_Kernel);

      -----------
      -- Check --
      -----------

      function Check (Value : String) return String is
      begin
         if Manager.Get (Value, True) /= null then
            return Value;
         else
            return "";
         end if;
      end Check;

      ---------------
      -- Mask_Name --
      ---------------

      function Mask_Name (Value : String) return String is
         N : constant String := Ada.Characters.Handling.To_Lower (Value);
      begin
         if N'Length > 2 and then N (N'First .. N'First + 1) = "a_" then
            return N (N'First + 2 .. N'Last);

         elsif N'Length > 3 and then N (N'First .. N'First + 2) = "an_" then
            return N (N'First + 3 .. N'Last);

         else
            return N;
         end if;
      end Mask_Name;

      -------------------
      -- Get_Modifiers --
      -------------------

      function Get_Modifiers (Modifiers : Modifiers_Array) return String is
         use Ada.Strings.Unbounded;

         M : Unbounded_String;
      begin
         for Index in Modifiers'Range loop
            M.Append
              ("-"
               & Mask_Name (SemanticTokenModifiers'Image (Modifiers (Index))));
         end loop;

         return To_String (M);
      end Get_Modifiers;

      Type_Name           : constant String := Mask_Name (Name);
      Type_Modifiers_Name : constant String :=
        Type_Name & Get_Modifiers (Modifiers);

      Arr     :
        Modifiers_Array
          (1 .. SemanticTokenModifiers'Pos (SemanticTokenModifiers'Last) + 1);
      Last    : Natural := 0;
      Mask    : Unsigned_128;
      Current : SemanticTokenModifiers;

      Selected_Style          : Ada.Strings.Unbounded.Unbounded_String;
      Selected_Style_Priority : Natural := 0;

      procedure Check_Style_Priority
        (Name : String; Modifiers : Modifiers_Array);
      --  Select one style from several possible based on the style
      --  priorities, for example aspect style should override others

      --------------------------
      -- Check_Style_Priority --
      --------------------------

      procedure Check_Style_Priority
        (Name : String; Modifiers : Modifiers_Array)
      is
         Current : Natural := 0;
      begin
         for M of Modifiers loop
            Current := Current + Modifiers_Priorities (M);
         end loop;

         if Selected_Style = "" or else Selected_Style_Priority < Current then
            Selected_Style_Priority := Current;
            Selected_Style := To_Unbounded_String (Name);
         end if;
      end Check_Style_Priority;

   begin
      if Check (Type_Modifiers_Name) /= "" then
         --  style with all modificators has been found
         return Type_Modifiers_Name;

      elsif Modifiers'Length > 2 then
         --  we don't have type style with all modificators,
         --  and have more than 2 modificator, try to recombine them

         Mask := 2 ** (Modifiers'Length) - 1;
         --  bitmask for recombination

         while Mask > 0 loop
            --  iterate over all possible variants
            Last := 0;

            --  iterate over all modificators
            for Index in 0 .. Modifiers'Length - 1 loop
               Current := Modifiers (Index + 1);

               if (Mask and Interfaces.Shift_Left (1, Index)) > 0 then
                  --  Modificator present in the style modificators
                  --  and allowed by the bitmask, add to the resulting array
                  Last := Last + 1;
                  Arr (Last) := Current;
               end if;
            end loop;

            --  do not process one modificator to force `TYPE.deprecated`
            --  case later
            if Last > 1 then
               declare
                  Style_Name : constant String :=
                    Type_Name & Get_Modifiers (Arr (1 .. Last));
               begin
                  if Check (Style_Name) /= "" then
                     Check_Style_Priority (Style_Name, Arr (1 .. Last));
                  end if;
               end;
            end if;

            Mask := Mask - 1;  --  remove one modifier from the bitmask
         end loop;
      end if;

      if Selected_Style /= "" then
         return To_String (Selected_Style);
      end if;

      --  we did not find a style with several modificators, try to find
      --  a style with one modificator
      if Modifiers'Length > 0 then
         for M of Modifiers loop
            --  special case to force show deprecated modificator
            if M = deprecated then
               declare
                  Style_Name : constant String :=
                    Type_Name
                    & Get_Modifiers (Modifiers_Array'(1 => deprecated));
               begin
                  if Check (Style_Name) /= "" then
                     return Style_Name;  --  the style has been found

                  else
                     --  return "fallback" deprecated when no other style
                     --  has been found
                     return Check (LSP_Deprecated_Style_Name);
                  end if;
               end;
            end if;
         end loop;

         for M of Modifiers loop
            declare
               Style_Name : constant String :=
                 Type_Name & Get_Modifiers (Modifiers_Array'(1 => M));
            begin
               if Check (Style_Name) /= "" then
                  --  the style has been found, check priority
                  Check_Style_Priority (Style_Name, Modifiers_Array'(1 => M));
               end if;
            end;
         end loop;
      end if;

      if Selected_Style /= "" then
         --  return priotirized style
         return To_String (Selected_Style);
      else
         --  return style for token itself if exist
         return Check (Type_Name);
      end if;
   end Check_Style_Name;

   -------------------
   -- Clear_Indexes --
   -------------------

   procedure Clear_Indexes is
   begin
      Module.Index := 1;
      Module.Prev_Line := 1;
      Module.Prev_Char := 1;
   end Clear_Indexes;

   -------------
   -- Execute --
   -------------

   overriding
   procedure Execute
     (Self   : On_File_Edited_Or_Reloaded;
      Kernel : not null access Kernel_Handle_Record'Class;
      File   : Virtual_File)
   is
      use GPS.Kernel.Preferences;
      Request : GPS.LSP_Client.Requests.Request_Access;
      Result  : Boolean;
   begin
      if LSP_Semantic_Highlighting.Get_Pref then
         Send_Request
           (Kernel  => Kernel,
            Data    => (File, 0, 0),
            Request => Request,
            Is_Sent => Result);

         if not Result then
            Store_Request ((File, 0, 0));
         end if;
      end if;
   end Execute;

   -------------
   -- Execute --
   -------------

   overriding
   procedure Execute
     (Self      : On_Highlight_Range;
      Kernel    : not null access GPS.Kernel.Kernel_Handle_Record'Class;
      File      : GNATCOLL.VFS.Virtual_File;
      From_Line : Integer;
      To_Line   : Integer)
   is
      pragma Unreferenced (Self);
      use GPS.Kernel.Preferences;

      Request : GPS.LSP_Client.Requests.Request_Access;
      Result  : Boolean;

   begin
      if LSP_Semantic_Highlighting.Get_Pref then
         Send_Request (Kernel, (File, From_Line, To_Line), Request, Result);
         if not Result then
            Store_Request ((File, From_Line, To_Line));
         end if;
      end if;
   end Execute;

   -------------
   -- Execute --
   -------------

   overriding
   procedure Execute
     (Self   : On_Clear_Highlighting;
      Kernel : not null access GPS.Kernel.Kernel_Handle_Record'Class;
      File   : GNATCOLL.VFS.Virtual_File)
   is
      Buffer : constant Editor_Buffer'Class :=
        Kernel.Get_Buffer_Factory.Get
          (File, Open_Buffer => False, Open_View => False);
   begin
      if Buffer /= Nil_Editor_Buffer then
         Remove_Highlighting_On_Lines (Buffer, 0, 0);
      end if;
   end Execute;

   ---------------------------
   -- Get_Supported_Options --
   ---------------------------

   function Get_Supported_Options
      return LSP.Structures.SemanticTokensClientCapabilities_Optional
   is

      function To_Wire_Name
        (Value : LSP.Enumerations.SemanticTokenTypes)
         return VSS.Strings.Virtual_String;
      --  Convert a SemanticTokenTypes literal to its LSP wire name. This
      --  cannot be derived from 'Image (which upper-cases identifiers,
      --  losing the wire protocol's camelCase spelling, e.g.
      --  "typeParameter"/"enumMember"), so it must mirror the spelling
      --  used by the generated LSP.Outputs.Write_SemanticTokenTypes.

      function To_Wire_Name
        (Value : LSP.Enumerations.SemanticTokenModifiers)
         return VSS.Strings.Virtual_String;
      --  Likewise for SemanticTokenModifiers (e.g. "globalVariable",
      --  "dispatchingCall", "defaultLibrary"), mirroring
      --  LSP.Outputs.Write_SemanticTokenModifiers.

      function Get_Supported_Token_Types
         return VSS.String_Vectors.Virtual_String_Vector;

      function Get_Supported_Token_Modifiers
         return VSS.String_Vectors.Virtual_String_Vector;

      ------------------
      -- To_Wire_Name --
      ------------------

      function To_Wire_Name
        (Value : LSP.Enumerations.SemanticTokenTypes)
         return VSS.Strings.Virtual_String
      is (VSS.Strings.Conversions.To_Virtual_String
            (case Value is
               when namespace               => "namespace",
               when a_type                  => "type",
               when class                   => "class",
               when enum                    => "enum",
               when an_interface            => "interface",
               when struct                  => "struct",
               when typeParameter           => "typeParameter",
               when parameter               => "parameter",
               when variable                => "variable",
               when property                => "property",
               when enumMember              => "enumMember",
               when event                   => "event",
               when a_function              => "function",
               when method                  => "method",
               when macro                   => "macro",
               when keyword                 => "keyword",
               when modifier                => "modifier",
               when comment                 => "comment",
               when LSP.Enumerations.string => "string",
               when number                  => "number",
               when regexp                  => "regexp",
               when operator                => "operator",
               when decorator               => "decorator"));

      ------------------
      -- To_Wire_Name --
      ------------------

      function To_Wire_Name
        (Value : LSP.Enumerations.SemanticTokenModifiers)
         return VSS.Strings.Virtual_String
      is (VSS.Strings.Conversions.To_Virtual_String
            (case Value is
               when LSP.Enumerations.declaration     => "declaration",
               when LSP.Enumerations.definition      => "definition",
               when LSP.Enumerations.readonly        => "readonly",
               when LSP.Enumerations.static          => "static",
               when LSP.Enumerations.deprecated      => "deprecated",
               when LSP.Enumerations.an_abstract     => "abstract",
               when LSP.Enumerations.async           => "async",
               when LSP.Enumerations.modification    => "modification",
               when LSP.Enumerations.documentation   => "documentation",
               when LSP.Enumerations.defaultLibrary  => "defaultLibrary",
               when LSP.Enumerations.globalVariable  => "globalVariable",
               when LSP.Enumerations.localVariable   => "localVariable",
               when LSP.Enumerations.dispatchingCall => "dispatchingCall"));

      -------------------------------
      -- Get_Supported_Token_Types --
      -------------------------------

      function Get_Supported_Token_Types
         return VSS.String_Vectors.Virtual_String_Vector
      is
         Result : VSS.String_Vectors.Virtual_String_Vector;
      begin
         for Item in SemanticTokenTypes'Range loop
            if Item /= event  --  skip unsupported
              and then Item /= method
              and then Item /= macro
              and then Item /= regexp
            then
               Result.Append (To_Wire_Name (Item));
            end if;
         end loop;

         return Result;
      end Get_Supported_Token_Types;

      -----------------------------------
      -- Get_Supported_Token_Modifiers --
      -----------------------------------

      function Get_Supported_Token_Modifiers
         return VSS.String_Vectors.Virtual_String_Vector
      is
         Result : VSS.String_Vectors.Virtual_String_Vector;

      begin
         for Item in SemanticTokenModifiers'Range loop
            --  skip unsupported
            if Item /= async then
               Result.Append (To_Wire_Name (Item));
            end if;
         end loop;

         return Result;
      end Get_Supported_Token_Modifiers;

      Formats : constant LSP.Structures.TokenFormat_Set :=
        (LSP.Enumerations.Relative => True);

   begin
      return
        (Is_Set => True,
         Value  =>
           (requests       =>
              (a_range => LSP.Constants.True,
               full    =>
                 (Is_Set => True,
                  Value  =>
                    (Is_Boolean => False, a_delta => (Is_Set => False)))),
            tokenTypes     => Get_Supported_Token_Types,
            tokenModifiers => Get_Supported_Token_Modifiers,
            formats        => Formats,
            others         => <>));
   end Get_Supported_Options;

   --------------------
   -- Get_Style_Name --
   --------------------

   function Get_Style_Name
     (T : LSP.Enumerations.SemanticTokenTypes) return String is
   begin
      return
        Check_Style_Name
          (LSP.Enumerations.SemanticTokenTypes'Image (T),
           Empty_Modifiers_Array);
   end Get_Style_Name;

   ---------------
   -- Get_Style --
   ---------------

   function Get_Style
     (Token_Type      : Natural;
      Token_Modifiers : Natural;
      Legend          : LSP.Structures.SemanticTokensLegend) return String
   is
      use Interfaces;

      Modifiers :
        Modifiers_Array
          (1 .. SemanticTokenModifiers'Pos (SemanticTokenModifiers'Last) + 1);
      Last      : Natural := 0;
      UInt      : Unsigned_32 := Unsigned_32 (Token_Modifiers);
      Index     : Positive := 1;
   begin
      while UInt /= 0 loop
         if (UInt and 1) = 1 then
            declare
               N : constant String :=
                 VSS.Strings.Conversions.To_UTF_8_String
                   (Legend.tokenModifiers.Element (Index));
            begin
               if N = "abstract" then
                  Last := Last + 1;
                  Modifiers (Last) := an_abstract;
               else
                  begin
                     Modifiers (Last + 1) := SemanticTokenModifiers'Value (N);
                     Last := Last + 1;
                  exception
                     when Constraint_Error =>
                        --  clangd includes custom non-standard modifiers
                        --  (e.g: 'globalScope', 'classScope') in its
                        --  SemanticTokensLegend, which aren't part of the
                        --  SemanticTokenModifiers enum.
                        null;
                  end;
               end if;
            end;
         end if;

         UInt := Shift_Right (UInt, 1);
         Index := Index + 1;
      end loop;

      return
        Check_Style_Name
          (VSS.Strings.Conversions.To_UTF_8_String
             (Legend.tokenTypes.Element (Token_Type + 1)),
           Modifiers (1 .. Last));
   end Get_Style;

   -------------------------------
   -- Get_SemanticTokens_Legend --
   -------------------------------

   function Get_SemanticTokens_Legend
     (Server : GPS.LSP_Client.Language_Servers.Language_Server_Access)
      return SemanticTokensLegend
   is
      use type GPS.LSP_Client.Language_Servers.Language_Server_Access;
   begin
      if Server = null
        or else
          not Server.Get_Client.Capabilities.semanticTokensProvider.Is_Set
      then
         return (others => <>);
      end if;

      declare
         subtype Options_Or_Registration is
           LSP
             .Structures
             .SemanticTokensOptions_Or_SemanticTokensRegistrationOptions;

         V : constant Options_Or_Registration :=
           Server.Get_Client.Capabilities.semanticTokensProvider.Value;
      begin
         return
           (if V.Is_SemanticTokensOptions
            then V.SemanticTokensOptions.legend
            else V.SemanticTokensRegistrationOptions.legend);
      end;
   end Get_SemanticTokens_Legend;

   -------------
   -- On_Idle --
   -------------

   function On_Idle return Boolean is
      use Result_Vectors;
      use type GPS.LSP_Client.Language_Servers.Language_Server_Access;

      Server  : GPS.LSP_Client.Language_Servers.Language_Server_Access;
      Max     : Positive;
      R       : Result_Type;
      Legend  : SemanticTokensLegend;
      Request : GPS.LSP_Client.Requests.Request_Access;
      Result  : Boolean;
   begin
      if Module.Get_Kernel.Is_In_Destruction then
         Module.Idle_ID := Glib.Main.No_Source_Id;
         return False;
      end if;

      while not Module.Postponed.Is_Empty loop
         Send_Request
           (Kernel  => Module.Get_Kernel,
            Data    => Module.Postponed.First_Element,
            Request => Request,
            Is_Sent => Result);

         if not Result then
            return True;
         else
            Module.Postponed.Delete_First;
         end if;
      end loop;

      if Module.Data.Is_Empty then
         Clear_Indexes;
         Module.Idle_ID := Glib.Main.No_Source_Id;
         return False;
      end if;

      R := Module.Data.First_Element;

      Server :=
        GPS.LSP_Module.Get_Language_Server
          (Module.Get_Kernel.Get_Language_Handler.Get_Language_From_File
             (R.Request.File));

      if Server = null then
         Module.Data.Clear;
         Clear_Indexes;
         Module.Idle_ID := Glib.Main.No_Source_Id;

         return False;
      end if;

      Legend := Get_SemanticTokens_Legend (Server);

      declare
         Buffer : constant Editor_Buffer'Class :=
           Module.Get_Kernel.Get_Buffer_Factory.Get
             (R.Request.File, Open_Buffer => False, Open_View => False);

         -------------
         -- Process --
         -------------

         procedure Process
           (Delta_Line      : Natural;
            Delta_Start     : Natural;
            Length          : Natural;
            Token_Type      : Natural;
            Token_Modifiers : Natural);

         procedure Process
           (Delta_Line      : Natural;
            Delta_Start     : Natural;
            Length          : Natural;
            Token_Type      : Natural;
            Token_Modifiers : Natural)
         is
            use Basic_Types;
            use type GNATCOLL.Xref.Visible_Column;

            Line : constant Integer := Module.Prev_Line + Delta_Line;
            Char : Visible_Column_Type;
            Len  : Visible_Column_Type;
         begin
            declare
               --  Delta_Start is an offset and not a visible_column
               Prev_Loc : constant Editor_Location'Class :=
                 (if Line = Module.Prev_Line
                  then Buffer.New_Location (Module.Prev_Line, Module.Prev_Char)
                  else
                    Buffer.New_Location_At_Line (Editable_Line_Type (Line)));
            begin
               Char :=
                 Buffer.New_Location
                   (Character_Offset (Prev_Loc.Offset + Delta_Start))
                   .Column;
            end;

            declare
               Name : constant String :=
                 Get_Style (Token_Type, Token_Modifiers, Legend);
            begin
               if Name /= "" then
                  Len := Char + Visible_Column_Type (Length);
                  Buffer.Apply_Style (Name, Line, Char, Len);
               end if;
            end;

            Module.Prev_Line := Line;
            Module.Prev_Char := Char;

         exception
            when E : others =>
               Trace (Me, E);
         end Process;

      begin
         if Buffer = Nil_Editor_Buffer then
            Module.Data.Delete_First;
            Clear_Indexes;
            return True;
         end if;

         if Module.Index = 1 then
            Remove_Highlighting_On_Lines
              (Buffer, R.Request.From, R.Request.To);
         end if;

         Max := Module.Index + Max_Count_On_Idle;
         while Module.Index <= Natural'Min (Max, Natural (R.Data.Length)) loop
            Process
              (Delta_Line      => R.Data.Element (Module.Index),
               Delta_Start     => R.Data.Element (Module.Index + 1),
               Length          => R.Data.Element (Module.Index + 2),
               Token_Type      => R.Data.Element (Module.Index + 3),
               Token_Modifiers => R.Data.Element (Module.Index + 4));

            Module.Index := Module.Index + 5;
         end loop;
      end;

      if Module.Index > Natural (R.Data.Length) then
         Module.Data.Delete_First;
         Clear_Indexes;
      end if;

      if Module.Data.Is_Empty then
         Module.Idle_ID := Glib.Main.No_Source_Id;
         return False;

      else
         return True;
      end if;
   end On_Idle;

   -----------------------
   -- On_Result_Message --
   -----------------------

   overriding
   procedure On_Result_Message
     (Self   : in out SemanticTokens_Full_Request;
      Result : LSP.Structures.SemanticTokens_Or_Null)
   is
      use Result_Vectors;
      Idx     : Positive := 1;
      Request : GPS.LSP_Client.Requests.Request_Access;
      Dummy   : Boolean;
   begin
      --  delete previous results for the same file
      while Idx <= Natural (Module.Data.Length) loop
         if Module.Data.Element (Idx).Request.File = Self.File then
            Module.Data.Delete (Idx);
            if Idx = 1 then
               Clear_Indexes;
            end if;
         else
            Idx := Idx + 1;
         end if;
      end loop;

      if Result.Is_Null then
         return;
      end if;

      declare
         Buffer : constant Editor_Buffer'Class :=
           Module.Get_Kernel.Get_Buffer_Factory.Get
             (Self.File, Open_Buffer => False, Open_View => False);
      begin
         if Buffer = Nil_Editor_Buffer then
            return;

         elsif Self.Version = Buffer.Version then
            --  store new result
            Module.Data.Append
              (Result_Type'((Self.File, 0, 0), Result.Value.data));

            if Module.Idle_ID = Glib.Main.No_Source_Id then
               --  register Idle
               Module.Idle_ID := Glib.Main.Idle_Add (On_Idle'Access);
            end if;

         else
            Send_Request
              (Module.Get_Kernel, (Self.File, 0, 0), Request, Dummy);
         end if;
      end;
   end On_Result_Message;

   ----------------------
   -- On_Error_Message --
   ----------------------

   overriding
   procedure On_Error_Message
     (Self    : in out SemanticTokens_Full_Request;
      Code    : LSP.Enumerations.ErrorCodes;
      Message : VSS.Strings.Virtual_String)
   is
      pragma Unreferenced (Code, Message);
      Idx : Positive := 1;
   begin
      --  delete previous results for the same file
      while Idx <= Natural (Module.Data.Length) loop
         if Module.Data.Element (Idx).Request.File = Self.File then
            Module.Data.Delete (Idx);
            if Idx = 1 then
               Clear_Indexes;
            end if;
         else
            Idx := Idx + 1;
         end if;
      end loop;
   end On_Error_Message;

   -----------------------
   -- On_Result_Message --
   -----------------------

   overriding
   procedure On_Result_Message
     (Self   : in out SemanticTokens_Range_Request;
      Result : LSP.Structures.SemanticTokens_Or_Null)
   is
      use type Basic_Types.Visible_Column_Type;

      procedure Fill_Semantic_Tooltip;
      --  Fills semantic tooltip with data

      ---------------------------
      -- Fill_Semantic_Tooltip --
      ---------------------------

      procedure Fill_Semantic_Tooltip is
         use VSS.Strings;

         use type GPS.LSP_Client.Language_Servers.Language_Server_Access;

         use type Interfaces.Unsigned_32;
         use type Gtk.Label.Gtk_Label;

         Server          :
           GPS.LSP_Client.Language_Servers.Language_Server_Access;
         Legend          : SemanticTokensLegend;
         Index, M_Index  : Integer := 1;
         Line, Prev_Line : Positive := 1;
         Char, Prev_Char : Basic_Types.Visible_Column_Type := 1;
         UInt            : Interfaces.Unsigned_32;
         Txt             : VSS.String_Vectors.Virtual_String_Vector;
      begin
         Server :=
           GPS.LSP_Module.Get_Language_Server
             (Module.Get_Kernel.Get_Language_Handler.Get_Language_From_File
                (Self.File));

         if Server = null then
            return;
         end if;

         declare
            Buffer : constant Editor_Buffer'Class :=
              Module.Get_Kernel.Get_Buffer_Factory.Get
                (Self.File, Open_Buffer => False, Open_View => False);
         begin
            if Buffer = Nil_Editor_Buffer then
               return;
            end if;

            Legend := Get_SemanticTokens_Legend (Server);

            while Index < Natural (Result.Value.data.Length) loop
               --  iterate over response lines to find the line we need
               --   (line for which the tooltip is triggered)

               Line := Prev_Line + Natural (Result.Value.data.Element (Index));

               if Line = Self.From then

                  if Line = Prev_Line then
                     --  relative char position
                     Char :=
                       Prev_Char
                       + Visible_Column_Type
                           (Result.Value.data.Element (Index + 1));
                  else
                     Char :=
                       Visible_Column_Type
                         (Result.Value.data.Element (Index + 1) + 1);
                  end if;

                  --  Find the token for the tooltip's queried location
                  --  e.g. starts before the needed column and end after
                  if Char <= Self.Column
                    and then
                      Char
                      + Visible_Column_Type
                          (Result.Value.data.Element (Index + 2) - 1)
                      >= Self.Column
                  then
                     --  Found a token for the queried tooltip's location

                     --  Add Semantic type information
                     Txt.Append
                       (VSS.Strings.Conversions.To_Virtual_String
                          ("Semantic type: ")
                        & Legend.tokenTypes.Element
                            (Natural (Result.Value.data.Element (Index + 3))
                             + 1));

                     UInt :=
                       Interfaces.Unsigned_32
                         (Result.Value.data.Element (Index + 4));

                     --  Check if we have modifiers
                     if UInt /= 0 then
                        Txt.Append ("Modifiers:");

                        --  Iterate over modifiers
                        while UInt /= 0 loop
                           if (UInt and 1) = 1 then
                              --  Modifier bit is set, add information about
                              --  this modifier
                              Txt.Append
                                (VSS.Strings.Conversions.To_Virtual_String
                                   ("          ")
                                 & Legend.tokenModifiers.Element (M_Index));
                           end if;

                           --  shift (discard) current bit to handle next one
                           UInt := Interfaces.Shift_Right (UInt, 1);
                           exit when UInt = 0; --  no more modifiers

                           M_Index := M_Index + 1;
                        end loop;
                     end if;
                  end if;
               end if;

               exit when Line > Self.From; --  we passsed over the line

               Prev_Line := Line;
               Prev_Char := Char;
               Index := Index + 5;
            end loop;
         end;

         if not Txt.Is_Empty then
            --  We collect some information, add it to the tooltip box
            declare
               L    : Gtk.Label.Gtk_Label;
               Hsep : Gtk.Separator.Gtk_Hseparator;
            begin
               Gtk.Label.Gtk_New (L);
               L.Set_Use_Markup (False);
               L.Set_Alignment (0.0, 0.0);
               L.Set_Single_Line_Mode (False);
               L.Set_Text
                 (VSS.Strings.Conversions.To_UTF_8_String
                    (Txt.Join_Lines (CR, False)));
               Self.Vbox.Pack_Start (L, False, False);

               Gtk.Separator.Gtk_New_Hseparator (Hsep);
               Self.Vbox.Pack_End (Hsep, False, False);
               Self.Vbox.Show_All;
            end;
         end if;
      end Fill_Semantic_Tooltip;

      Buffer  : constant Editor_Buffer'Class :=
        Module.Get_Kernel.Get_Buffer_Factory.Get
          (Self.File, Open_Buffer => False, Open_View => False);
      Request : GPS.LSP_Client.Requests.Request_Access;
      Dummy   : Boolean;
   begin
      if Result.Is_Null then
         return;
      end if;

      if Self.Column = 0 then
         --  Column is 0 so it is regular (not for tooltip) request
         --  to highlight source code

         if Buffer = Nil_Editor_Buffer then
            return;

         elsif Self.Version = Buffer.Version then
            Module.Data.Append
              (Result_Type'
                 ((Self.File, Self.From, Self.To), Result.Value.data));

            if Module.Idle_ID = Glib.Main.No_Source_Id then
               --  register Idle
               Module.Idle_ID := Glib.Main.Idle_Add (On_Idle'Access);
            end if;

         else
            Send_Request
              (Kernel  => Module.Get_Kernel,
               Data    => (Self.File, Self.From, Self.To),
               Request => Request,
               Is_Sent => Dummy);
         end if;

      elsif Self.Vbox /= null then
         --  Column is not 0 so it is semantic tooltip request and we still
         --  have the Vbox (i.e: tooltip was not destroyed)

         Gtk.Handlers.Disconnect
           (Object => Self.Vbox, Id => Self.Vbox_Destroyed_Handler_ID);

         Fill_Semantic_Tooltip;
      end if;
   end On_Result_Message;

   ----------------------
   -- On_Error_Message --
   ----------------------

   overriding
   procedure On_Error_Message
     (Self    : in out SemanticTokens_Range_Request;
      Code    : LSP.Enumerations.ErrorCodes;
      Message : VSS.Strings.Virtual_String)
   is
      use GPS.LSP_Client.Requests.SemanticTokens_Range;
   begin
      if Self.Vbox /= null then
         Gtk.Handlers.Disconnect
           (Object => Self.Vbox, Id => Self.Vbox_Destroyed_Handler_ID);
      end if;

      Abstract_SemanticTokens_Range_Request'Class (Self).On_Error_Message
        (Code => Code, Message => Message);
   end On_Error_Message;

   -----------------
   -- On_Rejected --
   -----------------

   overriding
   procedure On_Rejected
     (Self : in out SemanticTokens_Range_Request; Reason : Reject_Reason) is
   begin
      if Self.Vbox /= null then
         Gtk.Handlers.Disconnect
           (Object => Self.Vbox, Id => Self.Vbox_Destroyed_Handler_ID);
      end if;

      GPS.LSP_Client.Requests.SemanticTokens_Range.On_Rejected
        (Self   =>
           GPS
             .LSP_Client
             .Requests
             .SemanticTokens_Range
             .Abstract_SemanticTokens_Range_Request (Self),
         Reason => Reason);
   end On_Rejected;

   ----------------------------------
   -- Remove_Highlighting_On_Lines --
   ----------------------------------

   procedure Remove_Highlighting_On_Lines
     (Buffer : GPS.Editors.Editor_Buffer'Class; From : Integer; To : Integer)
   is
      use type GPS.Kernel.Style_Manager.Style_Access;

      function In_Clear (Token : SemanticTokenTypes) return Boolean;
      --  SemanticTokenType is in the Styles_To_Clear list, so we should
      --  clear the buffer from this style

      procedure Remove (Name : String);
      --  Call Remove_Style_On_Lines for the given style name

      --------------
      -- In_Clear --
      --------------

      function In_Clear (Token : SemanticTokenTypes) return Boolean is
      begin
         for Index in Styles_To_Clear'Range loop
            if Token = Styles_To_Clear (Index) then
               return True;
            end if;
         end loop;

         return False;
      end In_Clear;

      ------------
      -- Remove --
      ------------

      procedure Remove (Name : String) is
      begin
         if From = 0 then
            Buffer.Remove_Style (Name, 0);

         else
            Buffer.Remove_Style_On_Lines
              (Name,
               Basic_Types.Editable_Line_Type (From),
               Basic_Types.Editable_Line_Type (To));
         end if;
      end Remove;

      Style_Manager    :
        constant GPS.Kernel.Style_Manager.Style_Manager_Access :=
          GPS.Kernel.Style_Manager.Get_Style_Manager (Module.Get_Kernel);
      Styles           :
        constant GPS.Kernel.Style_Manager.Style_Vector.Vector :=
          Style_Manager.List_Styles;
      Deprecated_Style : constant GPS.Kernel.Style_Manager.Style_Access :=
        Style_Manager.Get (LSP_Deprecated_Style_Name, True);
   begin
      if Deprecated_Style /= null then
         Remove (LSP_Deprecated_Style_Name);
      end if;

      for J in SemanticTokenTypes'Range loop
         declare
            N : constant String := Get_Style_Name (J);
         begin
            if N /= "" then
               for Style of Styles loop
                  if GNATCOLL.Utils.Starts_With
                       (Style.Get_Name, N & (if In_Clear (J) then "" else "-"))
                  then
                     Remove (Style.Get_Name);
                  end if;
               end loop;
            end if;
         end;
      end loop;
   end Remove_Highlighting_On_Lines;

   ------------------
   -- Send_Request --
   ------------------

   procedure Send_Request
     (Kernel  : not null access Kernel_Handle_Record'Class;
      Data    : Request_Data;
      Request : out GPS.LSP_Client.Requests.Request_Access;
      Is_Sent : out Boolean)
   is
      use type GPS.LSP_Client.Language_Servers.Language_Server_Access;

      Server     : GPS.LSP_Client.Language_Servers.Language_Server_Access;
      Version    : Integer := 0;
      Line_Count : Natural := 0;

      function Send_Full_Request
        (Kernel : not null access Kernel_Handle_Record'Class;
         File   : Virtual_File) return Boolean;
      --  Send textDocument/semanticTokens/full request

      function Send_Range_Request
        (Kernel    : not null access Kernel_Handle_Record'Class;
         File      : Virtual_File;
         From_Line : Integer;
         To_Line   : Integer) return Boolean;
      --  Send textDocument/semanticTokens/range request

      -----------------------
      -- Send_Full_Request --
      -----------------------

      function Send_Full_Request
        (Kernel : not null access Kernel_Handle_Record'Class;
         File   : Virtual_File) return Boolean is
      begin
         Request :=
           new SemanticTokens_Full_Request'
             (LSP_Request
              with
                Kernel  => Kernel_Handle (Kernel),
                File    => File,
                Version => Version);

         if Request.Is_Request_Supported (Server.Get_Client.Capabilities) then
            return
              GPS.LSP_Client.Requests.Execute
                (Kernel.Get_Language_Handler.Get_Language_From_File (File),
                 Request_Access (Request));
         else
            --  Not supported, do not send
            return True;
         end if;
      end Send_Full_Request;

      ------------------------
      -- Send_Range_Request --
      ------------------------

      function Send_Range_Request
        (Kernel    : not null access Kernel_Handle_Record'Class;
         File      : Virtual_File;
         From_Line : Integer;
         To_Line   : Integer) return Boolean is
      begin
         Request :=
           new SemanticTokens_Range_Request'
             (LSP_Request
              with
                Kernel  => Kernel_Handle (Kernel),
                File    => File,
                From    => From_Line,
                To      => To_Line,
                Version => Version,
                others  => <>);

         if Request.Is_Request_Supported (Server.Get_Client.Capabilities) then
            return
              GPS.LSP_Client.Requests.Execute
                (Kernel.Get_Language_Handler.Get_Language_From_File (File),
                 Request_Access (Request));
         else
            --  Not supported, do not send
            return True;
         end if;
      end Send_Range_Request;

   begin
      Request := null;
      Is_Sent := False;
      Server :=
        GPS.LSP_Module.Get_Language_Server
          (Module.Get_Kernel.Get_Language_Handler.Get_Language_From_File
             (Data.File));

      if Server = null then
         Is_Sent := True;

      else
         declare
            Buffer : constant Editor_Buffer'Class :=
              Module.Get_Kernel.Get_Buffer_Factory.Get
                (Data.File, Open_Buffer => False, Open_View => False);
         begin
            if Buffer = Nil_Editor_Buffer then
               Is_Sent := True;
               return;
            else
               Version := Buffer.Version;
               Line_Count := Natural (Buffer.Lines_Count);
            end if;
         end;

         if Server.Get_Client.Is_Ready then
            if Data.From = 0 then
               Is_Sent := Send_Full_Request (Kernel, Data.File);
            else
               Is_Sent :=
                 Send_Range_Request
                   (Kernel,
                    Data.File,
                    Data.From,
                    Integer'Min (Data.To, Line_Count));
            end if;

         else
            Is_Sent := False;
         end if;
      end if;
   end Send_Request;

   -------------------
   -- Store_Request --
   -------------------

   procedure Store_Request (Data : Request_Data) is
   begin
      Module.Postponed.Append (Data);

      if Module.Idle_ID = Glib.Main.No_Source_Id then
         Module.Idle_ID := Glib.Main.Idle_Add (On_Idle'Access);
      end if;
   end Store_Request;

   -----------------------------------
   -- Create_Semantic_Token_Tooltip --
   -----------------------------------

   procedure Create_Semantic_Token_Tooltip
     (Tooltip_Hbox : Gtk_Hbox;
      File         : GNATCOLL.VFS.Virtual_File;
      Line         : Integer;
      Column       : Visible_Column_Type)
   is
      Request : GPS.LSP_Client.Requests.Request_Access;
      Result  : Boolean;
   begin
      if GPS.Kernel.Preferences.LSP_Show_Semantic_Tooltip.Get_Pref then
         Send_Request
           (Kernel  => Module.Get_Kernel,
            Data    => (File, Line, Line + 1),
            Request => Request,
            Is_Sent => Result);

         if Result and then Request /= null then
            declare
               R : constant SemanticTokens_Range_Request_Access :=
                 SemanticTokens_Range_Request_Access (Request);
            begin
               R.Column := Column;

               Gtk_New_Vbox (R.Vbox, Homogeneous => False);
               R.Vbox.Set_Name (Semantic_Tooltip_Box_Name);
               R.Vbox.Set_Hexpand (False);
               R.Vbox.Set_Spacing (0);

               Tooltip_Hbox.Pack_Start (R.Vbox, False, False);

               R.Vbox_Destroyed_Handler_ID :=
                 Tooltip_Destroyed_Callback.Object_Connect
                   (Widget      => R.Vbox,
                    Name        => Signal_Destroy,
                    Cb          => On_Tooltip_Destroyed'Access,
                    Slot_Object => R.Vbox,
                    User_Data   => R);
            end;
         end if;
      end if;
   end Create_Semantic_Token_Tooltip;

   --------------------------
   -- On_Tooltip_Destroyed --
   --------------------------

   procedure On_Tooltip_Destroyed
     (Widget    : access Gtk_Widget_Record'Class;
      Params    : Glib.Values.GValues;
      User_Data : SemanticTokens_Range_Request_Access)
   is
      pragma Unreferenced (Widget, Params);
   begin
      if User_Data /= null then
         User_Data.Vbox := null;
      end if;
   end On_Tooltip_Destroyed;

   --------------
   -- Register --
   --------------

   procedure Register (Kernel : Kernel_Handle) is
   begin
      Module := new Semantic_Tokens_Module_ID_Record;

      Register_Module
        (Module      => Module,
         Kernel      => Kernel,
         Module_Name => "LSP_Semantic_Tokens");

      File_Edited_Hook.Add (new On_File_Edited_Or_Reloaded);
      File_Reloaded_Hook.Add (new On_File_Edited_Or_Reloaded);
      Highlight_Range_Hook.Add (new On_Highlight_Range);
      Clear_Highlighting_Hook.Add (new On_Clear_Highlighting);
   end Register;

end GPS.LSP_Client.Editors.Semantic_Tokens;
