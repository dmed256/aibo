"""Track live approval IDs independently of the turn lifecycle."""

import sqlalchemy as sa
from alembic import op

revision = "0012_chat_approvals"
down_revision = "0011_chat_model_preferences"
branch_labels = None
depends_on = None


def upgrade() -> None:
    op.add_column("chats", sa.Column("pending_approval_ids", sa.JSON()))


def downgrade() -> None:
    op.drop_column("chats", "pending_approval_ids")
