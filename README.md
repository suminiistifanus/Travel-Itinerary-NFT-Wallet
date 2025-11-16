# Travel Itinerary NFT Wallet
A smart contract for managing travel-related digital assets as NFTs on the Stacks blockchain.

## 🎯 Features

- Mint travel NFTs (tickets, hotel bookings, passes)
- Transfer NFTs between wallets
- List NFTs for sale with expiration
- Purchase listed NFTs
- Store detailed booking metadata
- View token information and market listings

## 💡 Usage

### Minting a Travel NFT
```clarity
(contract-call? .travel-itinerary-nft-wallet mint
    recipient
    "https://example.com/metadata.json"
    "HOTEL"
    "Paris Hilton"
    u1677852800
    u1677939200
    u100000000
)
```

### Listing an NFT for Sale
```clarity
(contract-call? .travel-itinerary-nft-wallet list-token
    token-id
    price
    expiry-block
)
```

### Buying a Listed NFT
```clarity
(contract-call? .travel-itinerary-nft-wallet buy-token
    token-id
)
```

## 🔒 Security

- Owner-only operations
- Expiration checks
- Safe transfer mechanisms
- Price validation

## 🛠 Development

Built with Clarinet and implements SIP-009 NFT standard.
```
