(namespace "free")
(define-keyset "free.cyberfly_team" (read-keyset "cyberfly_team"))

(module cyberfly_chat GOVERNANCE

    (defcap GOVERNANCE ()
    (enforce-keyset "free.cyberfly_team")
    )

(defschema chat-registry-schema
    @doc "Store the account and its corresponding elliptic curve pubkey for encryption"
    account:string
    publicKey:string
    )

    (defschema contacts-schema
      @doc "Store users contacts to chat"
      contact_id:string
      account:string
      name:string
      created_by:string
      )

 (deftable chat-registry-table:{chat-registry-schema})
 (deftable contacts-table:{contacts-schema})

(defcap ACCOUNT_GUARD(account:string)
@doc "Verifies account meets format and belongs to caller"
(enforce (= "k:" (take 2 account)) "For security, only support k: accounts")
(enforce-guard   
    (at "guard" (coin.details account))
)
)
 (defun create-chat-registry(
  account:string 
  publicKey:string)
(with-capability(ACCOUNT_GUARD account)
(insert chat-registry-table account {
"account":account
,"publicKey":publicKey
})
)
)

(defun update-chat-registry(account:string publicKey:string)
  
(with-read chat-registry-table account {"account":=registry_account
}
(enforce (= account registry_account) "un authorized")
(with-capability(ACCOUNT_GUARD account)
(update chat-registry-table account {
  "account":account
  ,"publicKey":publicKey
})
  )
)
)

(defun get-chat-registry (account:string)
  @doc "get publicKey by account"
  (with-read chat-registry-table account
             {
              "account":=account
             ,"publicKey":=publicKey
             } {"account":account, "publicKey": publicKey}))
  
  (defun create-contact(contact_id:string
              account:string
              name:string
              created_by:string)
            (with-capability(ACCOUNT_GUARD created_by)
            (insert contacts-table contact_id {
            "contact_id":contact_id
            ,"account":account
            ,"name":name
            ,"created_by":created_by
            })
            )
            )
  (defun update-contact(contact_id:string account:string name:string created_by:string)
  
            (with-read contacts-table contact_id {"created_by":=contact_created_by
            }
            (enforce (= created_by contact_created_by) "Un authorized")
            (with-capability(ACCOUNT_GUARD created_by)
            (update contacts-table contact_id {
              "contact_id":contact_id
              ,"account":account
              ,"name":name
              ,"created_by":created_by
            })
              )
            )
            )
    (defun get-contacts(created_by:string)
            @doc "Return all the contacts created by a account"
            (select contacts-table (where 'created_by (= created_by)))
            )


)

(create-table chat-registry-table)
(create-table contacts-table)