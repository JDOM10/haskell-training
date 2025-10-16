{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

module Shortener (shortener) where

import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_)
import Data.Text (Text)
import qualified Data.Text.Lazy as LT
import Database.PostgreSQL.Simple (Connection (..), Only (..), ConnectInfo (..), close, connect, defaultConnectInfo, execute_, query, query_)
import Database.PostgreSQL.Simple.ToField (ToField)
import GHC.Generics (Generic)
import Network.HTTP.Types (status404)
import Text.Blaze.Html.Renderer.Text (renderHtml)
import qualified Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import Web.Scotty
import qualified Hardcoded

-- Estructura de datos para representar una URL acortada
data ShortenedUrl = ShortenedUrl
  { urlId :: Int
  , url :: Text
  } deriving (Show, Generic) 
  
-- | Crea una conexión a la base de datos usando los valores de Hardcoded
getConnection :: IO Connection
getConnection = connect
    $ defaultConnectInfo
      { connectHost = Hardcoded.host
      , connectPort = Hardcoded.portNumber
      , connectDatabase = Hardcoded.database
      , connectUser = Hardcoded.user
      , connectPassword = Hardcoded.password
      }

-- | Inicializa la base de datos creando la tabla si no existe
initializeDb :: Connection -> IO ()
initializeDb conn = do
  void $ execute_ conn "CREATE TABLE IF NOT EXISTS urls (id SERIAL PRIMARY KEY, url TEXT NOT NULL)"

-- | Inserta una nueva URL en la base de datos
insertUrl :: Connection -> Text -> IO Int
insertUrl conn urlText = do
  [Only id] <- query conn "INSERT INTO urls (url) VALUES (?) RETURNING id" (Only urlText)
  return id

-- | Obtiene todas las URLs almacenadas
getAllUrls :: Connection -> IO [ShortenedUrl]
getAllUrls conn = do
  rows <- query_ conn "SELECT id, url FROM urls ORDER BY id" :: IO [(Int, Text)]
  return $ map (\(id, urlText) -> ShortenedUrl id urlText) rows

-- | Busca una URL por su ID
getUrlById :: Connection -> Int -> IO (Maybe Text)
getUrlById conn urlId = do
  result <- query conn "SELECT url FROM urls WHERE id = ?" (Only urlId)
  case result of
    [Only url] -> return $ Just url
    _          -> return Nothing

-- | Función principal que inicia el servidor web
shortener :: IO ()
shortener = do
  conn <- getConnection
  initializeDb conn
  
  putStrLn "Servidor iniciado en http://localhost:3000"
  
  scotty 3000 $ do
    get "/" $ do
      -- Obtener todas las URLs de la base de datos
      urls <- liftIO $ getAllUrls conn
      html $ renderHtml $
        H.html $
          H.body $ do
            H.h1 "Shortener"
            H.form H.! A.method "post" H.! A.action "/" $ do
              H.input H.! A.type_ "text" H.! A.name "url" H.! A.placeholder "Ingresa una URL"
              H.input H.! A.type_ "submit" H.! A.value "Acortar URL"
            H.table H.! A.class_ "url-table" $ do
              H.tr $ do
                H.th "ID"
                H.th "URL Original"
                H.th "URL Acortada"
              for_ urls $ \shortenedUrl ->
                H.tr $ do
                  H.td (H.toHtml $ urlId shortenedUrl)
                  H.td (H.text $ url shortenedUrl)
                  H.td $ H.a H.! A.href (H.toValue $ "/" <> H.toValue (urlId shortenedUrl)) $
                    H.toHtml ("http://localhost:3000/" <> show (urlId shortenedUrl))
    
    post "/" $ do
      url <- formParam "url"
      -- Insertar la URL en la base de datos
      _ <- liftIO $ insertUrl conn url
      redirect "/"
    
    get "/:id" $ do
      id <- param "id"
      -- Buscar la URL por su ID en la base de datos
      maybeUrl <- liftIO $ getUrlById conn id
      case maybeUrl of
        Just url -> 
          redirect (LT.fromStrict url)
        Nothing -> do
          status status404
          html $ renderHtml $
            H.html $
              H.body $ do
                H.h1 "404 - URL no encontrada"
                H.p "La URL que buscas no existe o ha sido eliminada."
                H.a H.! A.href "/" $ "Volver a la página principal"