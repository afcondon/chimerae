-- | The site: the Wall of every chimera, and a page for each.
-- |
-- | Routes are hashes: `#/` is the Wall, `#/c/<recipe>` a chimera
-- | (`#/c/tree:1/sunburst`). A creature page's recipe can be edited, bred
-- | at random, or stepped through in the Wall's order; each change of
-- | recipe moves the drawing from the old chimera to the new.
module Chimera.Main (main) where

import Prelude

import Chimera.Body (Body, grow)
import Chimera.Clade (collection, hero)
import Chimera.Data.Flare (flare)
import Chimera.Data.Libraries (libraries)
import Chimera.Draw (Size, blend, drawing)
import Chimera.Form (Form(..), describe, forms, fromName, name)
import Chimera.Geometry (Room(..))
import Chimera.Hierarchy (Node, annotate, depthOf, prune, size)
import Chimera.Observe (observe)
import Chimera.Palette (Colouring, colouringFor, css, palettes)
import Chimera.Name (nameOf)
import Chimera.Rebus (rebus)
import Chimera.Recipe (Recipe(..), binomial, breed, every, formsOf, fromSlug, parse, print, recipe, toSlug)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number as Number
import Data.Number (pi, cos)
import Data.String (Pattern(..), stripPrefix)
import Data.Traversable (for_, traverse)
import Effect (Effect)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Now (now)
import Effect.Random (random)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Data.DateTime.Instant (unInstant)
import Data.Newtype (unwrap)
import Halogen as H
import Halogen.Aff as HA
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Halogen.VDom.Driver (runUI)
import Hylograph.HATS.InterpreterTick (clearContainer, rerender)
import Web.Event.Event (EventType(..))
import Web.Event.Event as Event
import Web.DOM.Element as Element
import Web.UIEvent.KeyboardEvent (KeyboardEvent)
import Web.UIEvent.KeyboardEvent as KeyboardEvent
import Control.Monad.Rec.Class (forever)
import Data.Tuple (Tuple(..))
import Chimera.Save (filenameFor, savePng, saveSvg)
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window as Window

main :: Effect Unit
main = HA.runHalogenAff do
  body <- HA.awaitBody
  runUI app unit body

-- The hierarchies -------------------------------------------------------------

data Dataset
  = Flare
  | Libraries

derive instance Eq Dataset

datasetName :: Dataset -> String
datasetName = case _ of
  Flare -> "flare, the D3 class hierarchy"
  Libraries -> "the Hylograph libraries, by module"

hierarchyOf :: Dataset -> Node
hierarchyOf = case _ of
  Flare -> flareNode
  Libraries -> librariesNode

flareNode :: Node
flareNode = annotate flare

librariesNode :: Node
librariesNode = annotate libraries

-- | Thumbnails are of flare cut at two levels: 111 nodes, small enough to
-- | draw a thousand of.
thumbNode :: Node
thumbNode = annotate (prune 2 flare)

cladeNode :: Node
cladeNode = annotate collection

wall :: Array Recipe
wall = every (depthOf thumbNode)

-- Pages -----------------------------------------------------------------------

data Route
  = Wall
  | Creature Recipe

routeOf :: String -> Route
routeOf hash = fromMaybe Wall do
  slug <- stripPrefix (Pattern "#/c/") hash
  Creature <$> fromSlug slug

type State =
  { route :: Route
  , dataset :: Dataset
  , draft :: String
  , shown :: Maybe { recipe :: Recipe, dataset :: Dataset, body :: Body }
  , colouring :: Maybe Colouring
  , generation :: Maybe (Ref Int)
  , unobserve :: Maybe (Ref (Effect Unit))
  , drift :: Maybe H.ForkId
  }

data Format
  = Svg
  | Png

data Action
  = Initialize
  | HashChanged
  | ChooseDataset Dataset
  | SetBandForm Int String
  | SetBandLevels Int String
  | SetRest String
  | AddBand
  | RemoveBand Int
  | EditDraft String
  | UseDraft
  | Breed
  | Step Int
  | ChoosePalette Int
  | TurnOffset String
  | OwnColours
  | Save Format
  | ToggleDrift
  | Wander
  | Key KeyboardEvent

app :: forall query input output m. MonadAff m => H.Component query input output m
app = H.mkComponent
  { initialState: \_ -> { route: Wall, dataset: Flare, draft: "", shown: Nothing, colouring: Nothing, generation: Nothing, unobserve: Nothing, drift: Nothing }
  , render
  , eval: H.mkEval $ H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  -- Keyed, so that changing page replaces the page rather than patching one
  -- into the other: the containers HATS draws into are never reused.
  HK.div [ HP.class_ (HH.ClassName "page") ] case state.route of
    Wall -> [ Tuple "wall" renderWall ]
    Creature r -> [ Tuple "creature" (renderCreature state r) ]

renderWall :: forall w i. HH.HTML w i
renderWall =
  HH.div [ HP.class_ (HH.ClassName "wall") ]
    [ HH.header [ HP.class_ (HH.ClassName "wall-head") ]
        [ HH.h1_ [ HH.text "Chimerae" ]
        , HH.p [ HP.class_ (HH.ClassName "motto") ]
            [ HH.text "“Your data scientists were so preoccupied with whether they could, they didn’t stop to think whether they should.”"
            , HH.span [ HP.class_ (HH.ClassName "after") ] [ HH.text " After Dr Ian Malcolm" ]
            ]
        ]
    , HH.div [ HP.id "hero", HP.class_ (HH.ClassName "hero-figure") ] []
    , HH.div [ HP.class_ (HH.ClassName "wall-intro") ]
        [ HH.p [ HP.class_ (HH.ClassName "lede") ]
            [ HH.text "A hierarchy drawn in a different form at each level. Every creature on this wall is the same data (flare, cut at two levels) and a recipe of a line or two naming which form each level takes; nothing else differs. There are "
            , HH.strong_ [ HH.text (show (Array.length wall)) ]
            , HH.text " of them, generated, not designed. Most are useless. Some might not be."
            ]
        , HH.p [ HP.class_ (HH.ClassName "lede lede--small") ]
            [ HH.text "Drawn with HATS, where a drawing is a value: each form hands each child a room, whatever form the child takes, and every creature can turn into any other point by point. Open one and step through them with ← and →, breed it, or let it drift." ]
        ]
    , section "Pure forms" "One form all the way down: the parents." (Array.filter isPure indexed)
    , section "Griffins" "Two forms, the seam at the first or second level." (Array.filter (\entry -> Array.length (formsOf entry.recipe) == 2) indexed)
    , section "Chimerae" "Three forms, a level each." (Array.filter (\entry -> Array.length (formsOf entry.recipe) == 3) indexed)
    ]
  where
  indexed = Array.mapWithIndex (\index r -> { index, recipe: r }) wall
  isPure entry = Array.length (formsOf entry.recipe) == 1

  section title blurb entries =
    HH.section [ HP.class_ (HH.ClassName "wall-section") ]
      [ HH.h2_ [ HH.text title, HH.span [ HP.class_ (HH.ClassName "count") ] [ HH.text (" " <> show (Array.length entries)) ] ]
      , HH.p [ HP.class_ (HH.ClassName "blurb") ] [ HH.text blurb ]
      , HH.div [ HP.class_ (HH.ClassName "cards") ] (card <$> entries)
      ]

  card entry =
    HH.a [ HP.class_ (HH.ClassName "card"), HP.href ("#/c/" <> toSlug entry.recipe) ]
      [ HH.div [ HP.class_ (HH.ClassName "thumb"), HP.id ("thumb-" <> show entry.index) ] []
      , HH.div [ HP.class_ (HH.ClassName "card-name") ] [ HH.text (binomial entry.recipe) ]
      , HH.div [ HP.class_ (HH.ClassName "card-recipe") ] [ HH.text (print entry.recipe) ]
      ]

renderCreature :: forall m. State -> Recipe -> H.ComponentHTML Action () m
renderCreature state r@(Recipe inner) =
  let glyph = nameOf r in
  HH.div [ HP.class_ (HH.ClassName "creature") ]
    [ HH.nav [ HP.class_ (HH.ClassName "creature-nav") ]
        [ HH.button [ HP.class_ (HH.ClassName "nav-step"), HE.onClick \_ -> Step (-1) ] [ HH.text "← previous" ]
        , HH.a [ HP.class_ (HH.ClassName "nav-top"), HP.href "#/" ] [ HH.text ("↑ all " <> show (Array.length wall)) ]
        , HH.button [ HP.class_ (HH.ClassName "nav-step"), HE.onClick \_ -> Step 1 ] [ HH.text "next →" ]
        ]
    , HH.header [ HP.class_ (HH.ClassName "creature-head") ]
        [ HH.div [ HP.class_ (HH.ClassName "names") ]
            [ HH.h1_ [ HH.text (binomial r) ]
            , HH.div [ HP.class_ (HH.ClassName "rebus-name") ]
                [ rebus 30.0 glyph
                , HH.span [ HP.class_ (HH.ClassName "alias") ] [ HH.text glyph.alias ]
                ]
            ]
        , HH.div [ HP.class_ (HH.ClassName "steps") ]
            [ HH.button [ HP.class_ (HH.ClassName "breed"), HE.onClick \_ -> Breed ] [ HH.text "Breed" ]
            , HH.button [ HP.class_ (HH.ClassName (if isJust state.drift then "drift on" else "drift")), HE.onClick \_ -> ToggleDrift ] [ HH.text (if isJust state.drift then "Stop drifting" else "Drift") ]
            , HH.button [ HE.onClick \_ -> Save Svg ] [ HH.text "Save SVG" ]
            , HH.button [ HE.onClick \_ -> Save Png ] [ HH.text "Save PNG" ]
            ]
        ]
    , HH.div [ HP.class_ (HH.ClassName "creature-body") ]
        [ HH.div [ HP.id "creature", HP.class_ (HH.ClassName "creature-figure") ] []
        , HH.aside [ HP.class_ (HH.ClassName "recipe") ]
            [ HH.h2_ [ HH.text "Recipe" ]
            , HH.div [ HP.class_ (HH.ClassName "bands") ]
                (Array.mapWithIndex band inner.bands <> [ restRow ])
            , HH.button [ HP.class_ (HH.ClassName "add"), HE.onClick \_ -> AddBand ] [ HH.text "+ a level" ]
            , HH.h2_ [ HH.text "As text" ]
            , HH.input
                [ HP.class_ (HH.ClassName "draft")
                , HP.value state.draft
                , HE.onValueInput EditDraft
                , HE.onValueChange \_ -> UseDraft
                ]
            , HH.h2_ [ HH.text "Data" ]
            , HH.div [ HP.class_ (HH.ClassName "datasets") ]
                ([ Flare, Libraries ] <#> \dataset ->
                    HH.button
                      [ HP.class_ (HH.ClassName (if dataset == state.dataset then "on" else "off"))
                      , HE.onClick \_ -> ChooseDataset dataset
                      ]
                      [ HH.text (datasetName dataset) ]
                )
            , HH.p [ HP.class_ (HH.ClassName "count-note") ]
                [ HH.text (show (size (hierarchyOf state.dataset)) <> " nodes, " <> show (depthOf (hierarchyOf state.dataset)) <> " levels below the root") ]
            , HH.h2_ [ HH.text "Colour" ]
            , HH.div [ HP.class_ (HH.ClassName "palettes") ]
                (Array.mapWithIndex swatch palettes)
            , HH.div [ HP.class_ (HH.ClassName "offset") ]
                [ HH.input
                    [ HP.type_ HP.InputRange
                    , HP.min 0.0
                    , HP.max 1.0
                    , HP.step (HP.Step 0.01)
                    , HP.value (show colouring.offset)
                    , HE.onValueInput TurnOffset
                    ]
                , HH.button [ HP.class_ (HH.ClassName (if isJust state.colouring then "own" else "own on")), HE.onClick \_ -> OwnColours ] [ HH.text "its own colours" ]
                ]
            , HH.p [ HP.class_ (HH.ClassName "count-note") ]
                [ HH.text (maybe "" (\p -> p.name <> (if p.plate > 0 then ", plate " <> show p.plate else "")) (Array.index palettes colouring.palette)) ]
            , HH.h2_ [ HH.text "Seams" ]
            , HH.ul [ HP.class_ (HH.ClassName "seams") ] seamItems
            , HH.h2_ [ HH.text "Its forms" ]
            , HH.ul [ HP.class_ (HH.ClassName "form-notes") ]
                (Array.nub (formsOf r) <#> \form -> HH.li_ [ HH.strong_ [ HH.text (name form) ], HH.text (": " <> describe form) ])
            ]
        ]
    ]
  where
  colouring = fromMaybe (colouringFor r) state.colouring

  swatch index palette =
    HH.button
      [ HP.class_ (HH.ClassName (if index == colouring.palette then "swatch on" else "swatch"))
      , HP.title palette.name
      , HE.onClick \_ -> ChoosePalette index
      ]
      (palette.colours <#> \c -> HH.span [ HP.style ("background:" <> css c) ] [])

  band index b =
    HH.div [ HP.class_ (HH.ClassName "band") ]
      [ formSelect b.form (SetBandForm index)
      , HH.select [ HE.onValueChange (SetBandLevels index) ]
          (Array.range 1 4 <#> \n -> HH.option [ HP.value (show n), HP.selected (n == b.levels) ] [ HH.text (show n <> (if n == 1 then " level" else " levels")) ])
      , HH.button [ HP.class_ (HH.ClassName "remove"), HE.onClick \_ -> RemoveBand index ] [ HH.text "×" ]
      ]

  restRow =
    HH.div [ HP.class_ (HH.ClassName "band band--rest") ]
      [ formSelect inner.rest SetRest, HH.span [ HP.class_ (HH.ClassName "rest-note") ] [ HH.text "all the way down" ] ]

  formSelect :: Form -> (String -> Action) -> H.ComponentHTML Action () m
  formSelect current act =
    HH.select [ HE.onValueChange act ]
      (forms <#> \form -> HH.option [ HP.value (name form), HP.selected (form == current) ] [ HH.text (name form) ])

  seamItems = case state.shown of
    Just shown | shown.recipe == r ->
      let
        grouped = Array.nubByEq (\a b -> a.above == b.above && a.below == b.below) shown.body.seams
      in
        if Array.null shown.body.seams then [ HH.li_ [ HH.text "None: one form all the way down." ] ]
        else grouped <#> \seam ->
          let
            those = Array.filter (\s -> s.above == seam.above && s.below == seam.below) shown.body.seams
            mean = Array.foldl (\acc s -> acc + s.waste) 0.0 those / Int.toNumber (max 1 (Array.length those))
          in
            HH.li_
              [ HH.text (name seam.above <> " → " <> name seam.below <> ": " <> show (Array.length those) <> (if Array.length those == 1 then " node" else " nodes") <> ", ")
              , HH.strong_ [ HH.text (show (Int.round (mean * 100.0)) <> "%") ]
              , HH.text " of each room unused"
              ]
    _ -> []

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  Initialize -> do
    generation <- H.liftEffect (Ref.new 0)
    unobserve <- H.liftEffect (Ref.new (pure unit))
    H.modify_ _ { generation = Just generation, unobserve = Just unobserve }
    w <- H.liftEffect window
    void $ H.subscribe (eventListener (EventType "hashchange") (Window.toEventTarget w) (const (Just HashChanged)))
    void $ H.subscribe (eventListener (EventType "keydown") (Window.toEventTarget w) (map Key <<< KeyboardEvent.fromEvent))
    handleAction HashChanged

  HashChanged -> do
    hash <- H.liftEffect (window >>= Window.location >>= Location.hash)
    stopObserving
    let route = routeOf hash
    previous <- H.gets _.route
    H.modify_ _ { route = route }
    -- A new page starts at the top (stepping between creatures stays put).
    case previous, route of
      Creature _, Creature _ -> pure unit
      _, _ -> H.liftEffect (window >>= Window.scroll 0 0)
    -- Let Halogen put the page's containers in the document first.
    H.liftAff (delay (Milliseconds 0.0))
    case route of
      Wall -> do
        stopDrifting
        H.modify_ _ { shown = Nothing }
        void $ H.liftEffect $ rerender "#hero" (hero cladeNode thumbNode \r -> window >>= Window.location >>= Location.setHash ("/c/" <> toSlug r))
        state <- H.get
        stop <- H.liftEffect $ observe ".thumb"
          { enter: drawThumb
          , leave: \id -> clearContainer ("#" <> id)
          }
        for_ state.unobserve \ref -> H.liftEffect (Ref.write stop ref)
      Creature r -> do
        H.modify_ _ { draft = print r }
        show' r

  ChooseDataset dataset -> do
    H.modify_ _ { dataset = dataset }
    state <- H.get
    case state.route of
      Creature r -> show' r
      Wall -> pure unit

  SetBandForm index word -> editRecipe \(Recipe r) ->
    recipe (fromMaybe r.bands (Array.modifyAt index (\b -> b { form = fromMaybe b.form (fromName word) }) r.bands)) r.rest

  SetBandLevels index word -> editRecipe \(Recipe r) ->
    recipe (fromMaybe r.bands (Array.modifyAt index (\b -> b { levels = fromMaybe b.levels (Int.fromString word) }) r.bands)) r.rest

  SetRest word -> editRecipe \(Recipe r) -> recipe r.bands (fromMaybe r.rest (fromName word))

  AddBand -> editRecipe \(Recipe r) ->
    let
      other = fromMaybe r.rest (Array.find (_ /= r.rest) forms)
    in
      recipe (Array.snoc r.bands { form: r.rest, levels: 1 }) other

  RemoveBand index -> editRecipe \(Recipe r) -> recipe (fromMaybe r.bands (Array.deleteAt index r.bands)) r.rest

  EditDraft text -> H.modify_ _ { draft = text }

  Save format -> do
    state <- H.get
    case state.route of
      Creature r -> H.liftEffect case format of
        Svg -> saveSvg "#creature" (filenameFor r <> ".svg")
        Png -> savePng "#creature" (filenameFor r <> ".png")
      Wall -> pure unit

  ToggleDrift -> do
    state <- H.get
    case state.drift of
      Just _ -> stopDrifting
      Nothing -> do
        fiber <- H.fork $ forever do
          H.liftAff (delay (Milliseconds 4000.0))
          handleAction Wander
        H.modify_ _ { drift = Just fiber }

  Wander -> do
    chance <- H.liftEffect random
    for_ (Array.index wall (Int.floor (chance * Int.toNumber (Array.length wall)))) go

  Key event -> do
    state <- H.get
    typing <- H.liftEffect (isTyping event)
    case state.route of
      Creature _ | not typing -> case KeyboardEvent.key event of
        "ArrowLeft" -> handleAction (Step (-1))
        "ArrowRight" -> handleAction (Step 1)
        _ -> pure unit
      _ -> pure unit

  ChoosePalette index -> recolour \c -> c { palette = index }

  TurnOffset text -> recolour \c -> c { offset = fromMaybe c.offset (Number.fromString text) }

  OwnColours -> do
    H.modify_ _ { colouring = Nothing }
    redraw

  UseDraft -> do
    state <- H.get
    for_ (parse state.draft) go

  Breed -> do
    state <- H.get
    chances <- H.liftEffect (traverse (const random) (Array.range 0 6))
    let
      pick c = fromMaybe (Recipe { bands: [], rest: Tree }) (Array.index wall (Int.floor (c * Int.toNumber (Array.length wall))))
      mother = case state.route of
        Creature r -> r
        Wall -> pick (at 5 chances)
      child = breed mother (pick (at 6 chances)) chances
    go child

  Step by -> do
    state <- H.get
    case state.route of
      Creature r -> do
        let
          here = fromMaybe 0 (Array.findIndex (_ == r) wall)
          count = Array.length wall
        for_ (Array.index wall (((here + by) `mod` count + count) `mod` count)) go
      Wall -> pure unit
  where
  go r = H.liftEffect (window >>= Window.location >>= Location.setHash ("/c/" <> toSlug r))
  editRecipe f = do
    state <- H.get
    case state.route of
      Creature r -> go (f r)
      Wall -> pure unit
  at i chances = fromMaybe 0.5 (Array.index chances i)
  recolour f = do
    state <- H.get
    case state.route of
      Creature r -> do
        H.modify_ _ { colouring = Just (f (fromMaybe (colouringFor r) state.colouring)) }
        redraw
      Wall -> pure unit
  redraw = do
    state <- H.get
    case state.route of
      Creature r -> show' r
      Wall -> pure unit

stopDrifting :: forall output m. MonadAff m => H.HalogenM State Action () output m Unit
stopDrifting = do
  state <- H.get
  for_ state.drift H.kill
  H.modify_ _ { drift = Nothing }

-- | Whether a key went to a field being typed in, which keeps its arrows.
isTyping :: KeyboardEvent -> Effect Boolean
isTyping event = pure case Event.target (KeyboardEvent.toEvent event) >>= Element.fromEventTarget of
  Just element -> Element.tagName element `Array.elem` [ "INPUT", "SELECT", "TEXTAREA" ]
  Nothing -> false

stopObserving :: forall output m. MonadAff m => H.HalogenM State Action () output m Unit
stopObserving = do
  state <- H.get
  for_ state.unobserve \ref -> H.liftEffect do
    stop <- Ref.read ref
    stop
    Ref.write (pure unit) ref

-- | Draw the creature for the recipe, moving from what is shown if it is of
-- | the same data.
show' :: forall output m. MonadAff m => Recipe -> H.HalogenM State Action () output m Unit
show' r = do
  state <- H.get
  let
    body = grow (fromMaybe (colouringFor r) state.colouring) r (hierarchyOf state.dataset) creatureRoom
    previous = case state.shown of
      Just shown | shown.dataset == state.dataset -> Just shown.body
      _ -> Nothing
  H.modify_ _ { shown = Just { recipe: r, dataset: state.dataset, body } }
  for_ state.generation \generation -> H.liftEffect case previous of
    Nothing -> do
      void $ Ref.modify (_ + 1) generation
      clearContainer "#creature"
      void $ rerender "#creature" (drawing { size: creatureSize, titled: true } body)
    Just from -> morph generation from body

-- | Move from one body to another over most of a second, by frames, until
-- | done or until a newer move starts.
morph :: Ref Int -> Body -> Body -> Effect Unit
morph generation from to = do
  mine <- Ref.modify (_ + 1) generation
  start <- now
  let
    frame = do
      current <- Ref.read generation
      when (current == mine) do
        at <- now
        let
          elapsed = unwrap (unInstant at) - unwrap (unInstant start)
          t = min 1.0 (elapsed / 900.0)
          eased = 0.5 - 0.5 * cos (pi * t)
        void $ rerender "#creature" (drawing { size: creatureSize, titled: true } (blend eased from to))
        when (t < 1.0) (void (window >>= Window.requestAnimationFrame frame))
  frame

drawThumb :: String -> Effect Unit
drawThumb id = case stripPrefix (Pattern "thumb-") id >>= Int.fromString >>= Array.index wall of
  Nothing -> pure unit
  Just r -> void $ rerender ("#" <> id) (drawing { size: thumbSize, titled: false } (grow (colouringFor r) r thumbNode thumbRoom))

creatureSize :: Size
creatureSize = { width: 960.0, height: 720.0 }

creatureRoom :: Room
creatureRoom = InBox { x0: 20.0, y0: 20.0, x1: 940.0, y1: 700.0 }

thumbSize :: Size
thumbSize = { width: 200.0, height: 200.0 }

thumbRoom :: Room
thumbRoom = InBox { x0: 6.0, y0: 6.0, x1: 194.0, y1: 194.0 }

