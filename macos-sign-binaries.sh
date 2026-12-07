rm -rf /Users/uib/gitwork/lazarus/opsi-script/opsi-script.app/Contents/Resources/skin
cp -R /Users/uib/gitwork/lazarus/opsi-script/skin /Users/uib/gitwork/lazarus/opsi-script/opsi-script.app/Contents/Resources/skin

/usr/bin/codesign  -o runtime --timestamp -s "Developer ID Application: uib gmbh (5H88T32F7P)" -fvvvv /Users/uib/gitwork/lazarus/opsi-script/opsi-script.app/
codesign -dv -r- /Users/uib/gitwork/lazarus/opsi-script/opsi-script.app/
/usr/bin/codesign  -o runtime --timestamp -s "Developer ID Application: uib gmbh (5H88T32F7P)" -fvvvv /Users/uib/gitwork/lazarus/opsi-script/opsi-script-nogui
codesign -dv -r- /Users/uib/gitwork/lazarus/opsi-script/opsi-script-nogui
/usr/bin/codesign  -o runtime --timestamp -s "Developer ID Application: uib gmbh (5H88T32F7P)" -fvvvv /Users/uib/gitwork/lazarus/opsiscriptstarter/opsiscriptstarter
codesign -dv -r- /Users/uib/gitwork/lazarus/opsiscriptstarter/opsiscriptstarter