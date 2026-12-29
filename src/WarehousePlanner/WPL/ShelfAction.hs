module WarehousePlanner.WPL.ShelfAction 
( runShelfActions
) where

import ClassyPrelude
import WarehousePlanner.Base
import WarehousePlanner.WPL.Types
import WarehousePlanner.WPL.Parser (wplParser)
import WarehousePlanner.Selector (parseBoxSelector, parseShelfSelector, printBoxSelector, parseBoxNumberSelector, parseSelector, applySelector)
import WarehousePlanner.ShelfOp
import Text.Megaparsec qualified as P
import Data.Map qualified as Map
import Control.Monad.State (gets)
import Data.List.NonEmpty (NonEmpty(..), nonEmpty)
import Data.List(nub, nubBy)
import Data.Text (replace)

runShelfActions :: (ShelfAction Statement -> WH s r) -> ShelfSelector -> WH s [r] 
runShelfActions runAction sel = do
   actionTexts <- getShelfActions
   case partitionEithers (map parseAction actionTexts) of
       ([], actions) -> do
          (sources, _others) <- partitionActions sel actions
          concat <$> mapM (runShelfAction runAction actions) sources
       (errs,_) -> error . unpack $ unlines errs
          
runShelfAction :: (ShelfAction a -> WH s r) -> [ShelfAction a] -> ShelfAction a -> WH s [r]
runShelfAction runAction others source = do
   -- check if done
   shelves <- getShelfActionShelves source
   let done = all isDone shelves
       isDone shelf = tagIsPresent shelf "@action-done"

   let actionName = show . map unShelfname . toList $ saShelves source
   when (any (flip tagIsPresent "@action-running") shelves) do
      error $ "LOOP detected when running action for " <> actionName
   if done
   then return []
   else do 
      -- marks has running first to avoid loop
      forM_ shelves $ void . updateShelfTags (fromTag'Operations $ [("@action-running", SetTag)])
      
      -- find "back" shelves which need to be adjusted
      backShelves <- case saBacks source of
                           [] -> return []
                           sels ->  do
                              let shelfList = toList shelves
                              allBackMs <- mapM getBackShelf shelfList
                              -- replace bad shelf by nothing
                              let backMs = map (>>= \b -> if any (flip applySelector b) sels then Just b else Nothing) allBackMs
                              return $ catMaybes backMs

      let backSelectors = map (\b -> selectAllShelves
                                          {sShelfSelectors = (Selector (NameMatches [MatchFull $ shelfName b])
                                                                       []
                                                             )
                                          }
                              )  backShelves
         


      -- exec dependencies first
      -- find it "others" (ie all other action) the one which matches the dependencies
      -- i.e. the actions for the dependencies
      let dependSelectorss = [ saDependencies source , saExtraShelves source , backSelectors]
      (depss, _) <- unzip <$> mapM (\dep -> partitionActions dep others) (concat dependSelectorss)
      let deps = concat depss
      deprss <- mapM (runShelfAction runAction others) $ nubBy ((==) `on` saShelves) deps
      
      -- check all dependencies have been done or have an action setup.
      depShelvess@[_, extraDepShelves, _] <- mapM ((concat <$>) . mapM findShelvesByBoxNameAndNames) dependSelectorss
      let depNotDone = filter (not . flip tagIsPresent "@action-locked") (concat depShelvess)
      unless (null depNotDone) do
         error $ "The following shelves are used has a dependencies but have no rules associated. Please set an action or tag them with @action-locked :"
               <> show (nub $ sort $ map (unpack . shelfName) depNotDone)
               <> " while running action for " <> actionName

      
      -- empty content
      s0 <- defaultShelf
      boxes <- filter (not . flip tagIsPresent "@action-locked") . concat <$> mapM findBoxByShelf shelves
      void $ mapM (assignShelf $ Just s0) boxes
      fmap concat $ forM shelves $ void . updateShelfTags (fromTag'Operations $ [ ("@action-done", SetTag)
                                                                   , ("@action-running", RemoveTag)
                                                                   , ("@action-locked", SetTag)
                                                                   , ("@action-used-deps", SetValues $ map unShelfname
                                                                                                     $ concatMap (toList . saShelves) deps
                                                                     )
                                                                   , ("@action-used-back-deps", SetValues $ map shelfName
                                                                                                     $ backShelves
                                                                     )
                                                                   ]
                                             )
      -- push all shelves
      let shelvesToPush = nub $ sort $ filter (not . flip tagIsPresent "@back-locked") $ toList shelves <> extraDepShelves
          shelfEmpty = null . _shelfBoxes
      adjustShelves PushCurrent shelvesToPush
      r <- runAction source
      adjustShelves PullCurrent . filter (not . shelfEmpty ) =<< mapM (findShelf . shelfId) shelvesToPush
      --                          ^^^^^^^^^^^^^^^^^^^^^^^^^^     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      --                                         |                         |
      --                                         |                         +-------- shelves need to be reloaded to get their new dimensions
      --                                         +---------------------------------- don't pull empty shelves, the get a 0 width and are not usable afterward
      return $ r : concat deprss
      
  
getShelfActions :: WH s [ShelfAction Text]
getShelfActions = do
  ids <- gets shelves
  shelves <- mapM findShelf ids
  let actions = mapMaybe actionFromShelf $ toList shelves
      -- group actions 
      actionBy = Map.fromListWith mergeAction [ (key a, a) 
                                              | a <- actions
                                              ]
  return  $ toList actionBy
  where mergeAction a1 a2 = ShelfAction (saAction a1) -- ^ we know a1 and a2 have the same action because we are grouping them by action
                                        (saShelves a1 <> saShelves a2)
                                        (saDependencies a1 <> saDependencies a2)
                                        (saBoxes a1)
                                        (headMay $ catMaybes [ saAutoBreak a1, saAutoBreak a2 ]) -- get first autBreak
                                        (saOrder a1) -- ^ part of the key
                                        (saExtraShelves a1 <> saExtraShelves a2)
                                        (saBacks a1 <> saBacks a2)
        key ShelfAction{..} = (saAction, printBoxSelector <$> saBoxes, saOrder )

  
actionFromShelf :: Shelf s -> Maybe (ShelfAction Text)
actionFromShelf shelf = let
  actionTextM = getTagValuem shelf "@action"
  shelfDeps = getTagValues shelf "@action-deps" -- shelf selector 
  fullDeps = getTagValues shelf "@action-deps?" -- can find shelves by box but need "/" for location
  extras = getTagValues shelf "@action-extra-deps"
  deps = parseShelfSelector <$> fullDeps <> map (cons '/') shelfDeps
  extra = parseShelfSelector <$> map (cons '/') extras
  backs = map parseSelector $ nub $ sort $ getTagValues shelf "@action-back-deps"  
  boxes = map parseBoxSelector $ nub $ sort $ getTagValues shelf "@pick" <> getTagValues shelf "@stock"
  break = parseSlotBreak <$> getTagValuem shelf "@start"
  order = parseBoxNumberSelector True . dropHat  <$> getTagValuem shelf "@order"
  --                                    ^^^^^^
  --                                      |
  --                                      +-- parseBoxNumberSelector doesn't expect a starting ^
  --                                          this is different from a normal selector
  --                                          so we remove a leading ^ to make it compatible with selectors
  dropHat t = case uncons t of 
                     Just ('^', number ) -> number
                     _ -> t

  in case actionTextM of 
     Nothing -> Nothing
     Just "" -> Nothing
     Just action -> Just $ ShelfAction { saAction = replace "$<semicolon>" ";" action
                                       , saShelves = pure (Shelfname $ shelfName shelf)
                                       , saDependencies = deps
                                       , saBoxes = boxes
                                       , saAutoBreak = break
                                       , saOrder = order
                                       , saExtraShelves = extra
                                       , saBacks = backs
                                       }
  
  
parseAction :: ShelfAction Text -> Either String (ShelfAction Statement)  
parseAction sa = case P.runParser wplParser (show $ saShelves sa) (saAction sa) of 
                  Left bundle -> Left $ P.errorBundlePretty bundle
                  Right [] -> Left $ "empty actions for : " <> show (saShelves sa)
                  Right (a:as) -> Right ShelfAction { saAction = Ors (a :| as)
                                                    , saShelves = saShelves sa
                                                    , saDependencies = saDependencies sa
                                                    , saBoxes = saBoxes sa
                                                    , saAutoBreak = saAutoBreak sa
                                                    , saOrder = saOrder sa
                                                    , saExtraShelves = saExtraShelves sa
                                                    , saBacks = saBacks sa
                                                    }
-- | Given a shelf selector keep actions (left) which one shelf matches the selector
partitionActions :: ShelfSelector -> [ShelfAction a] -> WH s ([ShelfAction a], [ShelfAction a])
partitionActions sel actions = do
   fromSelectorI <- findShelvesByBoxNameAndNames sel
   fromSelector <- mapM findShelf fromSelectorI
   let nameSet = setFromList $ map (Shelfname . shelfName) fromSelector :: Set Shelfname
   let keep s = any (`elem` nameSet) (saShelves s)
   return $ partition keep actions
   
  
   
getShelfActionShelves :: ShelfAction a -> WH s (NonEmpty (Shelf s))
getShelfActionShelves sa = do
  shelves <- traverse findShelfByName (saShelves sa)
  case nonEmpty $ catMaybes $ toList shelves of 
       Nothing -> error $ "No shelves found for " <> show (saShelves sa) -- bizarre since per construction action should have a valid shelf
       Just ne -> return ne



