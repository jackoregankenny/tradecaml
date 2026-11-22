(* Every library's modules under one name. *)

module Float_u = Colstore.Float_u
module Grow = Colstore.Grow
module Column = Colstore.Column
module Pyramid = Colstore.Pyramid
module Series = Colstore.Series
module Text = Scale.Text
module View = Scale.View
module Ticks = Scale.Ticks
module Lod = Downsample.Lod
module Bars = Market.Bars
module Interval = Market.Interval
module Gen = Market.Gen
module Book = Market.Book
module Footprint = Market.Footprint
module Kernel = Ta.Kernel
module Indicator = Ta.Indicator
module Candles = Engine.Candles
module Histogram = Engine.Histogram
module Model = Engine.Model
module Drawing = Engine.Drawing
module Profile = Engine.Profile
module Sessions = Engine.Sessions
module Style = Engine.Style
module Theme = Engine.Theme
module Feed = Engine.Feed
module Stats = Engine.Stats
module Bricks = Engine.Bricks
module Track = Engine.Track
module Lob = Lob
module Instrument = Md.Instrument
module Trades = Md.Trades
module Depth = Md.Depth
module Keymap = Keys.Keymap
module Fuzzy = Keys.Fuzzy
module Command = Keys.Command
module Datatable = Table.Datatable

(* The table's other public modules ([Source], [Schema], [Layout]…) have
   names too general for the top level, so they stay under [Table]. *)
module Table = Table
