# ⚔️ Battling NFTs Smart Contract

A Clarity smart contract that enables NFT battles on the Stacks blockchain! Create warrior NFTs with unique attributes and battle them against each other in epic PvP combat.

## 🎮 Features

- 🏗️ **Mint Battle NFTs** - Create unique warriors with custom attributes
- ⚔️ **PvP Battles** - Challenge other NFTs to combat
- 🎲 **Randomized Combat** - Battles use on-chain randomness for fair outcomes
- 📊 **Battle Statistics** - Track wins, losses, and win rates
- 🏆 **Leaderboards** - View NFT performance and rankings
- 🔄 **NFT Transfers** - Trade your battle-tested warriors

## 🚀 Quick Start

### Minting Your First Battle NFT

```clarity
(contract-call? .battling-nfts mint-nft "Fire Dragon" u80 u60 u90 u100)
```

Parameters:
- `name`: Your NFT's name (max 50 characters)
- `attack`: Attack power (1-100)
- `defense`: Defense rating (1-100) 
- `speed`: Speed stat (1-100)
- `health`: Health points (1-100)

### Creating a Battle

```clarity
(contract-call? .battling-nfts create-battle u1 u2)
```

Only the challenger's NFT owner can initiate battles.

### Executing the Battle

```clarity
(contract-call? .battling-nfts execute-battle u1)
```

Anyone can execute a pending battle to see the results!

## 🎯 Battle Mechanics

### Combat System
1. **Speed Check** - Faster NFT attacks first
2. **Damage Calculation** - `(attack - defense) + random(0-9)`
3. **Health Deduction** - Damage reduces opponent's health
4. **Victory Conditions** - First to reach 0 health loses, or highest remaining health wins

### Battle Outcomes
- 🥇 **Knockout Victory** - Opponent's health reaches 0
- 💪 **Health Victory** - Higher remaining health after both attacks
- 📈 **Stat Updates** - Winners gain +1 win, losers gain +1 loss

## 📋 Contract Functions

### Public Functions

| Function | Description | Parameters |
|----------|-------------|------------|
| `mint-nft` | Create a new battle NFT | name, attack, defense, speed, health |
| `transfer-nft` | Transfer NFT ownership | token-id, sender, recipient |
| `create-battle` | Challenge another NFT | challenger-id, opponent-id |
| `execute-battle` | Run the battle simulation | battle-id |
| `get-leaderboard` | Get NFT's battle statistics | token-id |

### Read-Only Functions

| Function | Description |
|----------|-------------|
| `get-nft-attributes` | View NFT's complete stats |
| `get-battle-info` | Check active battle details |
| `get-battle-result` | View completed battle results |
| `get-nft-owner` | Find NFT's current owner |
| `get-last-token-id` | Get total NFTs minted |

## 🔍 Example Usage

### Complete Battle

