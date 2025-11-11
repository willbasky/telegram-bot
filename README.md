# tech-telegram

## Running

### Run on prod

1. Copy config to project's root directory
```sh 
cp configs/config.dhall_prod config.dhall
```
2. Create `secrets` and add 
```conf
{ token = "telegram_bot_token" 
, apiKey = "api_key_header"
, pepperV1 = "pepper_addon_for_hashing"
, webhookUrl = "webhook_url"
, webhookPort = "port without as natural type (without quotes)"
}
```
3. Run command `just run-bot`
**For dev**  
4. Create `secrets.just` for ngrok. Add
```conf
ngrok_host := "ngrok_host"
ngrok_port := "ngrok_port"
```
5. Run command `just run-ngrok` in separate terminal

## Migration model backups in Redis 

**NB**: Migration occurs only once on launching bot. One needs to have just one backward compatibility with previous version. Migration is realized by two step: deserializing from old model and serializing to new model. So the migration occurs almost seamless. «Almost» because on deleting checked parameters user gets unchecked new ones.
1. Rewrite deserializer to fulfill the structure of the previous version
2. Update `ModelVersion` type.
3. Update version number in `backupModel` and `restoreModel`
4. After successful migrating one can delete custom serializers and previous version as well. And redeploy the bot again.
